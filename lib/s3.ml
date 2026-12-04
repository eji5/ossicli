(* An S3-compatible gateway in front of doggo.ninja, so existing S3 tools
   (rclone, rclone mount / FUSE, aws-cli, s3fs, mountpoint-s3, SDKs) work.

   Mapping:
   - One bucket (default "doggo"); object keys are the files' original
     names. When several files share a name, the newest keeps it and older
     ones appear as "name (shortName).ext".
   - Writing an existing key replaces the file in place, so its public URL
     stays. Writing a new key uploads a new file. Copies (and therefore
     renames) re-upload, because Pat has no server-side copy or rename.
   - Pat stores neither hashes nor user metadata, so ETags (MD5) and
     x-amz-meta-* of objects written through the gateway are kept in a local
     state file. Other objects get a stable synthetic ETag in multipart form
     ("<hex>-1"), which clients don't treat as an MD5.
   - Directory markers ("dir/" keys) are kept in memory only.
   - The file host ignores Range requests, so reads go through a local cache:
     a file is downloaded once and concurrent or ranged reads are served from
     the growing cache file. *)

let ( let* ) = Result.bind
let ( // ) = Filename.concat

type upload = {
  id : string;
  ukey : string;
  udir : string;
  initiated : float;
  umeta : (string * string) list;
  utype : string option;
  parts : (int, string * int) Hashtbl.t;  (** part number -> (binary md5, size) *)
}

type dl = { path : string; mutable finished : bool; mutable error : string option }
type meta = { m_updated : float; etag : string; user : (string * string) list }

type t = {
  api : Api.t;
  bucket : string;
  creds : Sigv4.credentials option;
  read_only : bool;
  ignore_macos_metadata : bool;
  ttl : float;
  log : (string -> unit) option;
  lock : Mutex.t;
  mutable index : (string, Api.file) Hashtbl.t;
  mutable sorted : string array option;
  mutable loaded_at : float;
  dirs : (string, unit) Hashtbl.t;
  downloads : (string, dl) Hashtbl.t;
  uploads : (string, upload) Hashtbl.t;
  state : (string, meta) Hashtbl.t;
  cache_dir : string;
  spool_dir : string;
  state_path : string;
}

let locked t f = Mutex.protect t.lock f

(* ---------- XML ---------- *)

let xml_escape s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (function
      | '&' -> Buffer.add_string b "&amp;"
      | '<' -> Buffer.add_string b "&lt;"
      | '>' -> Buffer.add_string b "&gt;"
      | '"' -> Buffer.add_string b "&quot;"
      | '\'' -> Buffer.add_string b "&apos;"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let xml_unescape s =
  List.fold_left
    (fun s (sub, by) -> Util.replace_all ~sub ~by s)
    s
    [ ("&lt;", "<"); ("&gt;", ">"); ("&quot;", "\""); ("&apos;", "'"); ("&amp;", "&") ]

let el name v = Printf.sprintf "<%s>%s</%s>" name (xml_escape v) name
let ns = "http://s3.amazonaws.com/doc/2006-03-01/"

let doc root inner =
  Printf.sprintf "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<%s xmlns=\"%s\">%s</%s>"
    root ns (String.concat "" inner) root

(* All values of <name>...</name> in a (client-supplied) document. *)
let xml_values name s =
  let o = "<" ^ name ^ ">" and c = "</" ^ name ^ ">" in
  let rec go i acc =
    match Highlight.find_from s i o with
    | None -> List.rev acc
    | Some j -> (
        let start = j + String.length o in
        match Highlight.find_from s start c with
        | None -> List.rev acc
        | Some k ->
            go (k + String.length c) (xml_unescape (String.sub s start (k - start)) :: acc)
        )
  in
  go 0 []

(* ---------- Responses ---------- *)

let request_id () = Sha256.to_hex (Util.random_bytes 8)

let error ?(headers = []) r ~status ~code ~message ?(resource = "") () =
  let body =
    Printf.sprintf "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<Error>%s%s%s%s</Error>"
      (el "Code" code) (el "Message" message) (el "Resource" resource)
      (el "RequestId" (request_id ()))
  in
  Httpd.respond r ~status
    ~headers:(("Content-Type", "application/xml") :: headers)
    ~body ()

let xml_ok ?(status = 200) ?(headers = []) r body =
  Httpd.respond r ~status
    ~headers:(("Content-Type", "application/xml") :: headers)
    ~body ()

let api_error r ?resource (e : Api.error) =
  match e with
  | Api.Not_found _ ->
      error r ~status:404 ~code:"NoSuchKey" ~message:"The specified key does not exist." ?resource ()
  | Api.Unauthorized m | Api.Api_error (403, m) ->
      error r ~status:403 ~code:"AccessDenied" ~message:("doggo.ninja: " ^ m) ?resource ()
  | Api.No_token -> error r ~status:403 ~code:"AccessDenied" ~message:(Api.error_to_string e) ?resource ()
  | e -> error r ~status:500 ~code:"InternalError" ~message:(Api.error_to_string e) ?resource ()
[@@ocamlformat "disable"]

(* ---------- Local state ---------- *)

let state_of_json j =
  let tbl = Hashtbl.create 64 in
  (match j with
  | `Assoc entries ->
      List.iter
        (fun (sn, v) ->
          match (Api.field "updatedAt" v, Api.field "etag" v) with
          | Some upd, Some (`String etag) ->
              let m_updated =
                match upd with `Float f -> f | `Int i -> float_of_int i | _ -> 0.
              in
              let user =
                match Api.field "meta" v with
                | Some (`Assoc l) ->
                    List.filter_map (function k, `String v -> Some (k, v) | _ -> None) l
                | _ -> []
              in
              Hashtbl.replace tbl sn { m_updated; etag; user }
          | _ -> ())
        entries
  | _ -> ());
  tbl

let save_state t =
  let entries =
    Hashtbl.fold
      (fun sn m acc ->
        ( sn,
          `Assoc
            [
              ("updatedAt", `Float m.m_updated);
              ("etag", `String m.etag);
              ("meta", `Assoc (List.map (fun (k, v) -> (k, `String v)) m.user));
            ] )
        :: acc)
      t.state []
  in
  ignore (Util.write_file_private t.state_path (Yojson.Safe.to_string (`Assoc entries)))

(* ---------- Index ---------- *)

let key_of_file (f : Api.file) =
  let n = f.original_name in
  let n =
    let i = ref 0 in
    while !i < String.length n && n.[!i] = '/' do
      incr i
    done;
    String.sub n !i (String.length n - !i)
  in
  if n = "" then f.short_name else n

(* "photo.png" + "UADWzr.png" -> "photo (UADWzr).png" *)
let duplicate_key key (f : Api.file) =
  let id =
    match String.rindex_opt f.short_name '.' with
    | Some i -> String.sub f.short_name 0 i
    | None -> f.short_name
  in
  let base = Filename.basename key in
  match String.rindex_opt base '.' with
  | Some i when i > 0 ->
      let cut = String.length key - String.length base + i in
      String.sub key 0 cut ^ " (" ^ id ^ ")" ^ String.sub key cut (String.length key - cut)
  | _ -> key ^ " (" ^ id ^ ")"

(* Files come newest first, so the newest of each name gets the plain key. *)
let build_index (files : Api.file list) =
  let tbl = Hashtbl.create ((List.length files * 2) + 16) in
  List.iter
    (fun f ->
      let k = key_of_file f in
      let k = if Hashtbl.mem tbl k then duplicate_key k f else k in
      let k = if Hashtbl.mem tbl k then k ^ "#" ^ f.short_name else k in
      Hashtbl.replace tbl k f)
    files;
  tbl

let refresh t =
  match Api.list_files t.api with
  | Error e -> Error e
  | Ok files ->
      let idx = build_index files in
      locked t (fun () ->
          t.index <- idx;
          t.sorted <- None;
          t.loaded_at <- Unix.gettimeofday ());
      Ok ()

let ensure_index ?(max_age = -1.) t =
  let max_age = if max_age < 0. then t.ttl else max_age in
  if Unix.gettimeofday () -. locked t (fun () -> t.loaded_at) > max_age then refresh t
  else Ok ()

let lookup t key =
  let* () = ensure_index t in
  match locked t (fun () -> Hashtbl.find_opt t.index key) with
  | Some f -> Ok (Some f)
  | None ->
      (* maybe created elsewhere moments ago *)
      let* () = ensure_index ~max_age:2. t in
      Ok (locked t (fun () -> Hashtbl.find_opt t.index key))

let sorted_keys t =
  locked t (fun () ->
      match t.sorted with
      | Some a -> a
      | None ->
          let keys = Hashtbl.fold (fun k _ acc -> k :: acc) t.index [] in
          let keys = Hashtbl.fold (fun k () acc -> if Hashtbl.mem t.index k then acc else k :: acc) t.dirs keys in
          let a = Array.of_list (List.sort_uniq String.compare keys) in
          t.sorted <- Some a;
          a)
[@@ocamlformat "disable"]

let index_set t key f =
  locked t (fun () ->
      (* a replaced file keeps its short name: drop any other key for it *)
      let stale =
        Hashtbl.fold
          (fun k (g : Api.file) acc -> if g.short_name = f.Api.short_name && k <> key then k :: acc else acc)
          t.index []
      in
      List.iter (Hashtbl.remove t.index) stale;
      Hashtbl.replace t.index key f;
      t.sorted <- None)
[@@ocamlformat "disable"]

let index_remove t key =
  locked t (fun () ->
      Hashtbl.remove t.index key;
      Hashtbl.remove t.dirs key;
      t.sorted <- None)

(* ---------- ETags & metadata ---------- *)

let synthetic_etag (f : Api.file) =
  Printf.sprintf "\"%s-1\""
    (Digest.to_hex (Digest.string (Printf.sprintf "%s@%.0f" f.short_name f.updated_at)))

let meta_of t (f : Api.file) =
  locked t (fun () ->
      match Hashtbl.find_opt t.state f.short_name with
      | Some m when m.m_updated = f.updated_at -> Some m
      | _ -> None)

let etag_of t f = match meta_of t f with Some m -> m.etag | None -> synthetic_etag f
let empty_etag = "\"" ^ Digest.to_hex (Digest.string "") ^ "\""

let set_meta t (f : Api.file) ~etag ~user =
  locked t (fun () ->
      Hashtbl.replace t.state f.short_name { m_updated = f.updated_at; etag; user };
      save_state t)

let user_meta_of_request (r : Httpd.request) =
  List.filter_map
    (fun (k, v) ->
      if Util.starts_with ~prefix:"x-amz-meta-" k then
        Some (String.sub k 11 (String.length k - 11), v)
      else None)
    r.headers

let object_headers t (f : Api.file) =
  let user = match meta_of t f with Some m -> m.user | None -> [] in
  [
    ("Content-Type", if f.mime_type = "" then "application/octet-stream" else f.mime_type);
    ("ETag", etag_of t f);
    ("Last-Modified", Util.http_date (f.updated_at /. 1000.));
    ("Accept-Ranges", "bytes");
    ("x-amz-meta-doggo-url", f.url);
    ("x-amz-meta-doggo-short-name", f.short_name);
  ]
  @ List.filter_map
      (fun (k, v) ->
        if Util.starts_with ~prefix:"doggo-" k then None else Some ("x-amz-meta-" ^ k, v))
      user

(* ---------- Read cache ---------- *)

let cache_path t (f : Api.file) =
  let safe = String.map (function '/' | '\\' | ':' -> '_' | c -> c) f.short_name in
  t.cache_dir // Printf.sprintf "%s-%.0f" safe f.updated_at

let file_size p =
  match Unix.stat p with st -> st.st_size | exception Unix.Unix_error _ -> -1

let start_download t (f : Api.file) =
  let path = cache_path t f in
  locked t (fun () ->
      match Hashtbl.find_opt t.downloads path with
      | Some d when d.error = None -> d
      | _ ->
          if file_size path = f.size then { path; finished = true; error = None }
          else
            let d = { path; finished = false; error = None } in
            Hashtbl.replace t.downloads path d;
            ignore
              (Thread.create
                 (fun () ->
                   let r = Api.download ~atomic:false t.api f ~dest:path in
                   locked t (fun () ->
                       (match r with
                       | Ok () -> d.finished <- true
                       | Error e ->
                           d.error <- Some (Api.error_to_string e);
                           d.finished <- true);
                       Hashtbl.remove t.downloads path))
                 ());
            d)

(* Wait until the cache holds [upto] bytes, or the download ends. *)
let rec wait_for d ~upto =
  if d.finished || file_size d.path >= upto then ()
  else (
    Thread.delay 0.02;
    wait_for d ~upto)

(* Stream [len] bytes from [start] while the cache file may still grow. *)
let stream_range r d ~start ~len =
  let fd = Unix.openfile d.path [ O_RDONLY; O_CLOEXEC ] 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      ignore (Unix.lseek fd start Unix.SEEK_SET);
      let buf = Bytes.create 65536 in
      let rec go remaining =
        if remaining > 0 then
          match Unix.read fd buf 0 (min remaining 65536) with
          | 0 ->
              if d.finished then (
                (* source shorter than advertised: abort the response *)
                r.Httpd.must_close <- true;
                failwith "short read")
              else (
                Thread.delay 0.02;
                go remaining)
          | n ->
              Httpd.write_body r buf 0 n;
              go (remaining - n)
      in
      go len;
      flush r.oc)

(* ---------- Ranges ---------- *)

let parse_range header size =
  match header with
  | None -> `Full
  | Some h -> (
      let h = String.trim h in
      if not (Util.starts_with ~prefix:"bytes=" h) then `Full
      else
        let spec = String.sub h 6 (String.length h - 6) in
        if String.contains spec ',' then `Full (* multiple ranges: send everything *)
        else
          match String.split_on_char '-' spec with
          | [ ""; suffix ] -> (
              match int_of_string_opt suffix with
              | Some n when n > 0 && size > 0 -> `Range (max 0 (size - n), size - 1)
              | _ -> `Invalid)
          | [ a; b ] -> (
              match (int_of_string_opt a, if b = "" then Some (size - 1) else int_of_string_opt b) with
              | Some s, Some e when s <= e && s < size -> `Range (s, min e (size - 1))
              | _ -> `Invalid)
          | _ -> `Invalid)
[@@ocamlformat "disable"]

(* ---------- Listing ---------- *)

type item = Key of string | Prefix of string

(* S3 listing semantics over sorted keys: [start] is exclusive (marker,
   start-after or continuation token). *)
let paginate ~keys ~prefix ~delimiter ~start ~max_keys =
  let items = ref [] and count = ref 0 and truncated = ref false in
  let last_prefix = ref "" in
  let skip_under =
    if delimiter <> "" && Util.ends_with ~suffix:delimiter start then start else ""
  in
  let n = Array.length keys in
  let i = ref 0 in
  while !i < n && not !truncated do
    let k = keys.(!i) in
    incr i;
    if Util.starts_with ~prefix k && String.compare k start > 0
       && not (skip_under <> "" && Util.starts_with ~prefix:skip_under k)
    then
      let rest = String.sub k (String.length prefix) (String.length k - String.length prefix) in
      let item =
        if delimiter = "" then Some (Key k)
        else
          match Highlight.find_from rest 0 delimiter with
          | Some j ->
              let p = prefix ^ String.sub rest 0 (j + String.length delimiter) in
              if p = !last_prefix then None else Some (Prefix p)
          | None -> Some (Key k)
      in
      match item with
      | None -> ()
      | Some it ->
          if !count >= max_keys then truncated := true
          else (
            (match it with Prefix p -> last_prefix := p | Key _ -> ());
            items := it :: !items;
            incr count)
  done;
  let items = List.rev !items in
  let last = match List.rev items with Key k :: _ | Prefix k :: _ -> Some k | [] -> None in
  (items, !truncated, last)
[@@ocamlformat "disable"]

let list_objects t r params ~v2 =
  let p k = List.assoc_opt k params in
  let* () = ensure_index t in
  let keys = sorted_keys t in
  let prefix = Option.value (p "prefix") ~default:"" in
  let delimiter = Option.value (p "delimiter") ~default:"" in
  let max_keys =
    match Option.bind (p "max-keys") int_of_string_opt with
    | Some n -> max 0 (min n 1000)
    | None -> 1000
  in
  let url = p "encoding-type" = Some "url" in
  let enc s = if url then Sigv4.uri_encode ~keep_slash:true s else s in
  let token = p "continuation-token" in
  let start =
    if v2 then
      match token with
      | Some tok -> Util.base64_decode tok
      | None -> Option.value (p "start-after") ~default:""
    else Option.value (p "marker") ~default:""
  in
  let items, truncated, last = paginate ~keys ~prefix ~delimiter ~start ~max_keys in
  let snapshot = locked t (fun () -> Hashtbl.copy t.index) in
  let contents =
    List.filter_map
      (function
        | Key k ->
            let size, modified, etag =
              match Hashtbl.find_opt snapshot k with
              | Some f -> (f.size, f.updated_at /. 1000., etag_of t f)
              | None -> (0, Unix.gettimeofday (), empty_etag) (* directory marker *)
            in
            Some
              (String.concat ""
                 [ "<Contents>"; el "Key" (enc k); el "LastModified" (Util.iso8601_ms modified);
                   el "ETag" etag; el "Size" (string_of_int size);
                   el "StorageClass" "STANDARD"; "</Contents>" ])
        | Prefix _ -> None)
      items
  in
  let prefixes =
    List.filter_map
      (function Prefix p -> Some ("<CommonPrefixes>" ^ el "Prefix" (enc p) ^ "</CommonPrefixes>") | Key _ -> None)
      items
  in
  let opt name = function Some v when v <> "" -> el name v | _ -> "" in
  let common =
    [ el "Name" t.bucket; el "Prefix" (enc prefix); el "MaxKeys" (string_of_int max_keys);
      opt "Delimiter" (Some (enc delimiter)); el "IsTruncated" (string_of_bool truncated);
      (if url then el "EncodingType" "url" else "") ]
  in
  let paging =
    if v2 then
      [ el "KeyCount" (string_of_int (List.length items)); opt "ContinuationToken" token;
        opt "StartAfter" (Option.map enc (p "start-after"));
        (match (truncated, last) with
         | true, Some l -> el "NextContinuationToken" (Util.base64_encode l)
         | _ -> "") ]
    else
      [ el "Marker" (enc start);
        (match (truncated, last) with true, Some l -> el "NextMarker" (enc l) | _ -> "") ]
  in
  Ok (xml_ok r (doc "ListBucketResult" (common @ paging @ contents @ prefixes)))
[@@ocamlformat "disable"]

(* ---------- Writes ---------- *)

let spool_file t =
  let* () = Util.mkdir_p ~perm:0o700 t.spool_dir in
  Ok (Filename.temp_file ~temp_dir:t.spool_dir "put-" ".tmp")

let generic_type = function
  | None | Some "" | Some "application/octet-stream" | Some "binary/octet-stream" -> true
  | Some _ -> false

let quoted_md5 path = "\"" ^ Digest.to_hex (Digest.file path) ^ "\""

(* Verify Content-MD5 / x-amz-content-sha256 of a spooled body. *)
let check_digests (r : Httpd.request) path =
  let md5_ok =
    match Httpd.header r "content-md5" with
    | Some b64 -> Util.base64_decode b64 = Digest.file path
    | None -> true
  in
  let sha_ok =
    match Httpd.header r "x-amz-content-sha256" with
    | Some h when String.length h = 64 && not (Util.starts_with ~prefix:"STREAMING-" h) ->
        String.lowercase_ascii h = Sha256.to_hex (Sha256.file path)
    | _ -> true
  in
  if not md5_ok then Error ("BadDigest", "The Content-MD5 you specified did not match what we received.")
  else if not sha_ok then
    Error ("XAmzContentSHA256Mismatch", "The provided x-amz-content-sha256 does not match what was computed.")
  else Ok ()
[@@ocamlformat "disable"]

(* Upload [path] as [key], replacing the existing file (and keeping its
   URL) if there is one. Takes ownership of [path]. *)
let store t ~key ~path ~etag ~user ~content_type =
  let finish () = try Sys.remove path with Sys_error _ -> () in
  match lookup t key with
  | Error e ->
      finish ();
      Error e
  | Ok existing -> (
      let mime_type =
        if generic_type content_type then Mime.of_filename key else content_type
      in
      let result =
        match existing with
        | Some f ->
            Api.replace ?mime_type ~original_name:f.original_name t.api f.short_name path
        | None -> Api.upload ?mime_type ~original_name:key t.api path
      in
      match result with
      | Error e ->
          finish ();
          Error e
      | Ok nf ->
          index_set t key nf;
          set_meta t nf ~etag ~user;
          (* keep the bytes as the read cache for the new version *)
          (match Util.mkdir_p ~perm:0o700 t.cache_dir with
          | Ok () when file_size path = nf.size -> (
              try Sys.rename path (cache_path t nf) with Sys_error _ -> finish ())
          | _ -> finish ());
          Ok nf)

let read_only_error r =
  error r ~status:403 ~code:"AccessDenied"
    ~message:"This gateway is read-only (--read-only)." ()

let put_object t r key =
  let* tmp = Result.map_error (fun e -> Api.Network e) (spool_file t) in
  let _size = Httpd.body_to_file r tmp in
  match check_digests r tmp with
  | Error (code, message) ->
      Sys.remove tmp;
      Ok (error r ~status:400 ~code ~message ())
  | Ok () ->
      if Util.ends_with ~suffix:"/" key && file_size tmp = 0 then (
        Sys.remove tmp;
        locked t (fun () ->
            Hashtbl.replace t.dirs key ();
            t.sorted <- None);
        Ok (Httpd.respond r ~status:200 ~headers:[ ("ETag", empty_etag) ] ()))
      else
        let etag = quoted_md5 tmp in
        let* _ =
          store t ~key ~path:tmp ~etag ~user:(user_meta_of_request r)
            ~content_type:(Httpd.header r "content-type")
        in
        Ok (Httpd.respond r ~status:200 ~headers:[ ("ETag", etag) ] ())

let parse_copy_source t src =
  let src = Sigv4.uri_decode src in
  let src = match String.index_opt src '?' with Some i -> String.sub src 0 i | None -> src in
  let src = if Util.starts_with ~prefix:"/" src then String.sub src 1 (String.length src - 1) else src in
  match String.index_opt src '/' with
  | Some i when String.sub src 0 i = t.bucket -> Some (String.sub src (i + 1) (String.length src - i - 1))
  | _ -> None
[@@ocamlformat "disable"]

let copy_result r (f : Api.file) etag =
  xml_ok r
    (doc "CopyObjectResult"
       [ el "LastModified" (Util.iso8601_ms (f.updated_at /. 1000.)); el "ETag" etag ])

let copy_object t r ~src ~key =
  match parse_copy_source t src with
  | None ->
      Ok (error r ~status:404 ~code:"NoSuchBucket" ~message:"The source bucket does not exist." ())
  | Some src_key -> (
      let* found = lookup t src_key in
      match found with
      | None -> Ok (api_error r ~resource:src_key (Api.Not_found src_key))
      | Some sf ->
          let replace_meta =
            Option.map String.uppercase_ascii (Httpd.header r "x-amz-metadata-directive")
            = Some "REPLACE"
          in
          let user =
            if replace_meta then user_meta_of_request r
            else match meta_of t sf with Some m -> m.user | None -> []
          in
          if src_key = key then (
            (* metadata update in place (e.g. touch/chmod through s3fs) *)
            let etag = etag_of t sf in
            set_meta t sf ~etag ~user;
            Ok (copy_result r sf etag))
          else
            let d = start_download t sf in
            wait_for d ~upto:max_int;
            match d.error with
            | Some e -> Ok (error r ~status:500 ~code:"InternalError" ~message:e ())
            | None ->
                let* tmp = Result.map_error (fun e -> Api.Network e) (spool_file t) in
                (match Util.read_file d.path with
                | Ok data -> Out_channel.with_open_bin tmp (fun oc -> output_string oc data)
                | Error _ -> ());
                let etag = quoted_md5 tmp in
                let* nf =
                  store t ~key ~path:tmp ~etag ~user
                    ~content_type:(if replace_meta then Httpd.header r "content-type" else Some sf.mime_type)
                in
                Ok (copy_result r nf etag))
[@@ocamlformat "disable"]

let delete_key t key =
  if locked t (fun () -> Hashtbl.mem t.dirs key) then (
    index_remove t key;
    Ok ())
  else
    let* found = lookup t key in
    match found with
    | None -> Ok () (* S3 deletes are idempotent *)
    | Some f -> (
        match Api.delete t.api f.short_name with
        | Ok () | Error (Api.Not_found _) ->
            index_remove t key;
            locked t (fun () ->
                Hashtbl.remove t.state f.short_name;
                save_state t);
            Ok ()
        | Error e -> Error e)

let delete_objects t r =
  let body = Httpd.body_to_string r in
  let keys = xml_values "Key" body in
  let quiet = xml_values "Quiet" body = [ "true" ] in
  let results =
    List.map
      (fun k ->
        match delete_key t k with
        | Ok () -> if quiet then "" else "<Deleted>" ^ el "Key" k ^ "</Deleted>"
        | Error e ->
            "<Error>" ^ el "Key" k ^ el "Code" "InternalError"
            ^ el "Message" (Api.error_to_string e)
            ^ "</Error>")
      keys
  in
  xml_ok r (doc "DeleteResult" results)

(* ---------- Multipart uploads ---------- *)

let create_upload t r key =
  let id = Sha256.to_hex (Util.random_bytes 16) in
  let udir = t.spool_dir // ("mpu-" ^ id) in
  match Util.mkdir_p ~perm:0o700 udir with
  | Error e -> error r ~status:500 ~code:"InternalError" ~message:e ()
  | Ok () ->
      let u =
        { id; ukey = key; udir; initiated = Unix.gettimeofday ();
          umeta = user_meta_of_request r; utype = Httpd.header r "content-type";
          parts = Hashtbl.create 16 }
      in
      locked t (fun () -> Hashtbl.replace t.uploads id u);
      xml_ok r
        (doc "InitiateMultipartUploadResult"
           [ el "Bucket" t.bucket; el "Key" key; el "UploadId" id ])
[@@ocamlformat "disable"]

let find_upload t r id =
  match locked t (fun () -> Hashtbl.find_opt t.uploads id) with
  | Some u -> Ok u
  | None ->
      Error
        (error r ~status:404 ~code:"NoSuchUpload"
           ~message:"The specified multipart upload does not exist." ())

let part_path u n = u.udir // Printf.sprintf "%05d" n

let upload_part t r ~id ~part =
  match find_upload t r id with
  | Error resp -> resp
  | Ok u -> (
      match int_of_string_opt part with
      | Some n when n >= 1 && n <= 10000 -> (
          let p = part_path u n in
          let size = Httpd.body_to_file r p in
          match check_digests r p with
          | Error (code, message) -> error r ~status:400 ~code ~message ()
          | Ok () ->
              let md5 = Digest.file p in
              locked t (fun () -> Hashtbl.replace u.parts n (md5, size));
              Httpd.respond r ~status:200
                ~headers:[ ("ETag", "\"" ^ Digest.to_hex md5 ^ "\"") ]
                ())
      | _ ->
          error r ~status:400 ~code:"InvalidArgument" ~message:"Invalid part number." ())

let remove_upload t u =
  locked t (fun () -> Hashtbl.remove t.uploads u.id);
  (try Array.iter (fun f -> Sys.remove (u.udir // f)) (Sys.readdir u.udir)
   with Sys_error _ -> ());
  try Sys.rmdir u.udir with Sys_error _ -> ()

let complete_upload t r ~id =
  match find_upload t r id with
  | Error resp -> Ok resp
  | Ok u -> (
      let body = Httpd.body_to_string r in
      let numbers = List.filter_map int_of_string_opt (xml_values "PartNumber" body) in
      let numbers = if numbers = [] then List.sort compare (Hashtbl.fold (fun n _ acc -> n :: acc) u.parts []) else numbers in
      match List.find_opt (fun n -> not (Hashtbl.mem u.parts n)) numbers with
      | Some n -> Ok (error r ~status:400 ~code:"InvalidPart" ~message:(Printf.sprintf "Part %d was never uploaded." n) ())
      | None ->
          let* tmp = Result.map_error (fun e -> Api.Network e) (spool_file t) in
          Out_channel.with_open_bin tmp (fun oc ->
              List.iter
                (fun n ->
                  In_channel.with_open_bin (part_path u n) (fun ic ->
                      let buf = Bytes.create 65536 in
                      let rec go () =
                        match In_channel.input ic buf 0 65536 with
                        | 0 -> ()
                        | k -> Out_channel.output oc buf 0 k; go ()
                      in
                      go ()))
                numbers);
          let md5s = String.concat "" (List.map (fun n -> fst (Hashtbl.find u.parts n)) numbers) in
          let etag = Printf.sprintf "\"%s-%d\"" (Digest.to_hex (Digest.string md5s)) (List.length numbers) in
          let result = store t ~key:u.ukey ~path:tmp ~etag ~user:u.umeta ~content_type:u.utype in
          remove_upload t u;
          let* nf = result in
          Ok
            (xml_ok r
               (doc "CompleteMultipartUploadResult"
                  [ el "Location" nf.url; el "Bucket" t.bucket; el "Key" u.ukey; el "ETag" etag ])))
[@@ocamlformat "disable"]

let list_uploads t r =
  let ups = locked t (fun () -> Hashtbl.fold (fun _ u acc -> u :: acc) t.uploads []) in
  xml_ok r
    (doc "ListMultipartUploadsResult"
       ([ el "Bucket" t.bucket; el "IsTruncated" "false" ]
       @ List.map
           (fun u ->
             "<Upload>" ^ el "Key" u.ukey ^ el "UploadId" u.id
             ^ el "Initiated" (Util.iso8601_ms u.initiated)
             ^ "</Upload>")
           ups))

let list_parts t r ~id =
  match find_upload t r id with
  | Error resp -> resp
  | Ok u ->
      let parts =
        locked t (fun () -> Hashtbl.fold (fun n p acc -> (n, p) :: acc) u.parts [])
        |> List.sort compare
      in
      xml_ok r
        (doc "ListPartsResult"
           ([
              el "Bucket" t.bucket;
              el "Key" u.ukey;
              el "UploadId" u.id;
              el "IsTruncated" "false";
            ]
           @ List.map
               (fun (n, (md5, size)) ->
                 "<Part>"
                 ^ el "PartNumber" (string_of_int n)
                 ^ el "ETag" ("\"" ^ Digest.to_hex md5 ^ "\"")
                 ^ el "Size" (string_of_int size)
                 ^ "</Part>")
               parts))

(* ---------- Reads ---------- *)

let get_object t r key ~head =
  let* found = lookup t key in
  match found with
  | None when locked t (fun () -> Hashtbl.mem t.dirs key) ->
      Ok (Httpd.respond r ~status:200 ~headers:[ ("ETag", empty_etag); ("Content-Type", "application/x-directory") ] ())
  | None -> Ok (api_error r ~resource:key (Api.Not_found key))
  | Some f -> (
      let headers = object_headers t f in
      match parse_range (Httpd.header r "range") f.size with
      | `Invalid ->
          Ok (error r ~status:416 ~code:"InvalidRange" ~message:"The requested range is not satisfiable."
                ~headers:[ ("Content-Range", Printf.sprintf "bytes */%d" f.size) ] ())
      | (`Full | `Range _) as range ->
          let status, start, len, extra =
            match range with
            | `Range (s, e) -> (206, s, e - s + 1, [ ("Content-Range", Printf.sprintf "bytes %d-%d/%d" s e f.size) ])
            | _ -> (200, 0, f.size, [])
          in
          if head || len = 0 then (
            Httpd.send_headers r ~status ~headers:(headers @ extra) ~length:len ();
            flush r.oc;
            Ok ())
          else
            let d = start_download t f in
            wait_for d ~upto:(start + 1);
            match d.error with
            | Some e when file_size d.path < start + len ->
                Ok (error r ~status:500 ~code:"InternalError" ~message:e ())
            | _ ->
                Httpd.send_headers r ~status ~headers:(headers @ extra) ~length:len ();
                stream_range r d ~start ~len;
                Ok ())
[@@ocamlformat "disable"]

(* ---------- Routing ---------- *)

let list_buckets t r =
  xml_ok r
    (doc "ListAllMyBucketsResult"
       [ "<Owner>"; el "ID" "ossicli"; el "DisplayName" "ossicli"; "</Owner><Buckets><Bucket>";
         el "Name" t.bucket; el "CreationDate" "2020-01-01T00:00:00.000Z";
         "</Bucket></Buckets>" ])
[@@ocamlformat "disable"]

let authorize t (r : Httpd.request) params =
  match t.creds with
  | None -> Ok ()
  | Some creds -> (
      let sr = { Sigv4.meth = r.meth; raw_path = r.path; query = params; headers = r.headers } in
      match Sigv4.verify creds sr with
      | Ok _ -> Ok ()
      | Error Sigv4.Missing ->
          Error ("AccessDenied", "This gateway requires AWS Signature V4 credentials: run `ossicli s3 credentials`.")
      | Error Invalid_access_key ->
          Error ("InvalidAccessKeyId", "The access key ID does not match this gateway's (see `ossicli s3 credentials`).")
      | Error Bad_signature ->
          Error ("SignatureDoesNotMatch", "The request signature does not match. Check the secret access key.")
      | Error (Malformed m) -> Error ("AccessDenied", m))
[@@ocamlformat "disable"]

(* Path-style ("/bucket/key") or virtual-hosted ("bucket.host/key"). *)
let split_target t (r : Httpd.request) =
  let path = Sigv4.uri_decode r.path in
  let path = if Util.starts_with ~prefix:"/" path then String.sub path 1 (String.length path - 1) else path in
  let host = Option.value (Httpd.header r "host") ~default:"" in
  if Util.starts_with ~prefix:(t.bucket ^ ".") host then (t.bucket, path)
  else
    match String.index_opt path '/' with
    | Some i -> (String.sub path 0 i, String.sub path (i + 1) (String.length path - i - 1))
    | None -> (path, "")
[@@ocamlformat "disable"]

let not_implemented r what =
  error r ~status:501 ~code:"NotImplemented"
    ~message:(what ^ " is not supported by the doggo.ninja gateway.")
    ()

let writes_allowed t r f = if t.read_only then Ok (read_only_error r) else f ()

(* Metadata macOS writes onto any volume it can: AppleDouble "._name"
   companions holding extended attributes (such as the quarantine flag on
   downloads), Finder's .DS_Store, and volume housekeeping directories.
   Through a mounted bucket, each would become a public upload. *)
let macos_metadata key =
  let segments = String.split_on_char '/' key in
  let base = List.fold_left (fun _ s -> s) "" segments in
  Util.starts_with ~prefix:"._" base
  || List.mem base [ ".DS_Store"; ".localized"; ".apdisk" ]
  || List.exists
       (fun s ->
         List.mem s
           [
             ".Spotlight-V100";
             ".Trashes";
             ".fseventsd";
             ".TemporaryItems";
             ".DocumentRevisions-V100";
           ])
       segments

(* With --ignore-macos-metadata, writes to such keys succeed without uploading
   anything: the objects never exist, and clients (an rclone mount, say) don't
   keep retrying them as they would after an error. *)
let discard_put t r =
  let* tmp = Result.map_error (fun e -> Api.Network e) (spool_file t) in
  let _size = Httpd.body_to_file r tmp in
  let etag = quoted_md5 tmp in
  Sys.remove tmp;
  Ok (Httpd.respond r ~status:200 ~headers:[ ("ETag", etag) ] ())

let discard_copy r =
  xml_ok r
    (doc "CopyObjectResult"
       [
         el "LastModified" (Util.iso8601_ms (Unix.gettimeofday ())); el "ETag" empty_etag;
       ])

let ignored t key = t.ignore_macos_metadata && macos_metadata key

let dispatch t (r : Httpd.request) =
  let params = Sigv4.parse_query r.query in
  let has k = List.mem_assoc k params and p k = List.assoc_opt k params in
  match authorize t r params with
  | Error (code, message) -> Ok (error r ~status:403 ~code ~message ())
  | Ok () -> (
      let bucket, key = split_target t r in
      match (r.meth, bucket, key) with
      | "GET", "", _ -> Ok (list_buckets t r)
      | _, "", _ -> Ok (error r ~status:405 ~code:"MethodNotAllowed" ~message:"Not allowed on the service." ())
      | _, b, _ when b <> t.bucket ->
          Ok (error r ~status:404 ~code:"NoSuchBucket" ~message:(Printf.sprintf "Only the bucket %S exists." t.bucket) ~resource:b ())
      (* bucket *)
      | "HEAD", _, "" -> Ok (Httpd.respond r ~status:200 ~headers:[ ("x-amz-bucket-region", "us-east-1") ] ())
      | "GET", _, "" when has "location" -> Ok (xml_ok r (doc "LocationConstraint" []))
      | "GET", _, "" when has "versioning" -> Ok (xml_ok r (doc "VersioningConfiguration" []))
      | "GET", _, "" when has "uploads" -> Ok (list_uploads t r)
      | "GET", _, "" when has "acl" || has "policy" || has "lifecycle" || has "cors" || has "tagging" ->
          Ok (not_implemented r "This bucket sub-resource")
      | "GET", _, "" -> list_objects t r params ~v2:(p "list-type" = Some "2")
      | "PUT", _, "" -> Ok (Httpd.respond r ~status:200 ()) (* CreateBucket on the existing bucket *)
      | "POST", _, "" when has "delete" -> writes_allowed t r (fun () -> Ok (delete_objects t r))
      | _, _, "" -> Ok (not_implemented r "This bucket operation")
      (* objects *)
      | ("GET" | "HEAD"), _, _ when has "uploadId" ->
          Ok (list_parts t r ~id:(Option.get (p "uploadId")))
      | "GET", _, k -> get_object t r k ~head:false
      | "HEAD", _, k -> get_object t r k ~head:true
      | "PUT", _, _ when has "partNumber" && has "uploadId" ->
          writes_allowed t r (fun () ->
              if Httpd.header r "x-amz-copy-source" <> None then Ok (not_implemented r "UploadPartCopy")
              else Ok (upload_part t r ~id:(Option.get (p "uploadId")) ~part:(Option.get (p "partNumber"))))
      | "PUT", _, _ when has "tagging" || has "acl" -> Ok (Httpd.respond r ~status:200 ())
      | "PUT", _, k ->
          writes_allowed t r (fun () ->
              match Httpd.header r "x-amz-copy-source" with
              | Some _ when ignored t k -> Ok (discard_copy r)
              | Some src -> copy_object t r ~src ~key:k
              | None when ignored t k -> discard_put t r
              | None -> put_object t r k)
      | "POST", _, k when has "uploads" -> writes_allowed t r (fun () -> Ok (create_upload t r k))
      | "POST", _, _ when has "uploadId" ->
          writes_allowed t r (fun () -> complete_upload t r ~id:(Option.get (p "uploadId")))
      | "DELETE", _, _ when has "uploadId" ->
          writes_allowed t r (fun () ->
              match find_upload t r (Option.get (p "uploadId")) with
              | Error resp -> Ok resp
              | Ok u -> remove_upload t u; Ok (Httpd.respond r ~status:204 ()))
      | "DELETE", _, k ->
          writes_allowed t r (fun () ->
              let* () = delete_key t k in
              Ok (Httpd.respond r ~status:204 ()))
      | _ -> Ok (not_implemented r "This operation"))
[@@ocamlformat "disable"]

let handle t (r : Httpd.request) =
  let t0 = Unix.gettimeofday () in
  (match dispatch t r with Ok () -> () | Error e -> if r.status = 0 then api_error r e);
  match t.log with
  | None -> ()
  | Some log ->
      log
        (Printf.sprintf "%s %s%s -> %d (%s, %.0f ms)" r.meth r.path
           (if r.query = "" then "" else "?" ^ r.query)
           r.status (Util.human_size r.sent)
           ((Unix.gettimeofday () -. t0) *. 1000.))

(* ---------- Setup ---------- *)

let state_home () =
  match Util.getenv "XDG_STATE_HOME" with
  | Some d -> d
  | None -> Util.home () // ".local" // "state"

let cache_home () =
  match Util.getenv "XDG_CACHE_HOME" with Some d -> d | None -> Util.home () // ".cache"

let create ?log ?(read_only = false) ?(ignore_macos_metadata = false) ?(ttl = 15.) ~bucket
    ~creds api =
  let cache_dir = cache_home () // "ossicli" // "s3" in
  let state_dir = state_home () // "ossicli" in
  let state_path = state_dir // "s3-state.json" in
  let* () = Util.mkdir_p ~perm:0o700 cache_dir in
  let* () = Util.mkdir_p ~perm:0o700 state_dir in
  let state =
    match Util.read_file state_path with
    | Ok s -> ( try state_of_json (Yojson.Safe.from_string s) with _ -> Hashtbl.create 16)
    | Error _ -> Hashtbl.create 16
  in
  Ok
    {
      api; bucket; creds; read_only; ignore_macos_metadata; ttl; log; lock = Mutex.create ();
      index = Hashtbl.create 16; sorted = None; loaded_at = neg_infinity;
      dirs = Hashtbl.create 16; downloads = Hashtbl.create 8; uploads = Hashtbl.create 8;
      state; cache_dir; spool_dir = cache_dir // "spool"; state_path;
    }
[@@ocamlformat "disable"]

(* Remove cached files older than a week and stale spool files. *)
let prune t =
  let cutoff = Unix.gettimeofday () -. (7. *. 86400.) in
  let clean dir ~older =
    match Sys.readdir dir with
    | exception Sys_error _ -> ()
    | entries ->
        Array.iter
          (fun e ->
            let p = dir // e in
            match Unix.stat p with
            | st when st.st_kind = S_REG && st.st_mtime < older -> (try Sys.remove p with Sys_error _ -> ())
            | _ -> ()
            | exception Unix.Unix_error _ -> ())
          entries
  in
  clean t.cache_dir ~older:cutoff;
  clean t.spool_dir ~older:(Unix.gettimeofday () -. 86400.)
[@@ocamlformat "disable"]

(* ---------- Credentials ---------- *)

let credentials_path () = Config.dir () // "s3-credentials.json"

let load_credentials ~create:allow_create =
  match (Util.getenv "OSSICLI_S3_ACCESS_KEY", Util.getenv "OSSICLI_S3_SECRET_KEY") with
  | Some access_key, Some secret_key -> Ok ({ Sigv4.access_key; secret_key }, `Env)
  | _ ->
      let path = credentials_path () in
      if Sys.file_exists path then
        let* () = Config.check_token_file ~what:"S3 credentials file" path in
        let* s = Util.read_file path in
        match Yojson.Safe.from_string s with
        | exception Yojson.Json_error e -> Error (path ^ ": " ^ e)
        | j -> (
            match (Api.field "access_key_id" j, Api.field "secret_access_key" j) with
            | Some (`String access_key), Some (`String secret_key) ->
                Ok ({ Sigv4.access_key; secret_key }, `File path)
            | _ -> Error (path ^ ": missing access_key_id / secret_access_key"))
      else if not allow_create then Error "no S3 credentials yet"
      else
        let access_key = "OSSI" ^ Util.random_token 16 in
        let secret_key =
          Util.random_token
            ~alphabet:"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789" 40
        in
        let json =
          Yojson.Safe.pretty_to_string
            (`Assoc
               [
                 ("access_key_id", `String access_key);
                 ("secret_access_key", `String secret_key);
               ])
        in
        let* path = Config.save_secret_file "s3-credentials.json" (json ^ "\n") in
        Ok ({ Sigv4.access_key; secret_key }, `Created path)
