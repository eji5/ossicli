(* Client for Pat, doggo.ninja's API (https://pat.doggo.ninja/v1/docs). *)

let default_base_url = "https://pat.doggo.ninja"

type file = {
  url : string;
  short_name : string;
  original_name : string;
  mime_type : string;
  size : int;  (** bytes *)
  hits : int;  (** uncached hits *)
  updated_at : float;  (** JavaScript timestamp (ms) *)
}

type user = {
  id : string;
  name : string;
  admin : bool;
  usage : int;  (** bytes *)
  preferred_domain : string;
}

type error =
  | No_token
  | Unauthorized of string
  | Not_found of string
  | Api_error of int * string
  | Network of string
  | Bad_response of string

let error_to_string = function
  | No_token ->
      "No doggo.ninja token configured. Run `ossicli login`, or set DOGGO_TOKEN (or \
       DOGGO_TOKEN_FILE)."
  | Unauthorized msg ->
      Printf.sprintf
        "Unauthorized (%s). Your token is missing, invalid or revoked; run `ossicli \
         login` again."
        msg
  | Not_found msg -> Printf.sprintf "Not found: %s" msg
  | Api_error (status, msg) ->
      Printf.sprintf "doggo.ninja returned HTTP %d: %s" status msg
  | Network msg -> msg
  | Bad_response msg -> Printf.sprintf "Unexpected response from doggo.ninja: %s" msg

type t = { base_url : string; token : string option; send : Http.send }

let strip_trailing_slashes s =
  let n = ref (String.length s) in
  while !n > 0 && s.[!n - 1] = '/' do
    decr n
  done;
  String.sub s 0 !n

let create ?(base_url = default_base_url) ?(send = Http.curl) ?token () =
  { base_url = strip_trailing_slashes base_url; token; send }

(* ---------- URL building ---------- *)

let pct_encode s =
  let b = Buffer.create (String.length s * 3) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' ->
          Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents b

let endpoint t path params =
  let query =
    match params with
    | [] -> ""
    | ps -> "?" ^ String.concat "&" (List.map (fun (k, v) -> k ^ "=" ^ pct_encode v) ps)
  in
  t.base_url ^ path ^ query

(* Accept "UADWzr.png", "/UADWzr.png" or "https://doggo.ninja/UADWzr.png". *)
let normalize_short_name s =
  let s = String.trim s in
  let s = match String.index_opt s '?' with Some i -> String.sub s 0 i | None -> s in
  let s = match String.index_opt s '#' with Some i -> String.sub s 0 i | None -> s in
  let s = strip_trailing_slashes s in
  match String.rindex_opt s '/' with
  | Some i -> String.sub s (i + 1) (String.length s - i - 1)
  | None -> s

(* ---------- JSON decoding ---------- *)

let field name = function `Assoc l -> List.assoc_opt name l | _ -> None
let str name j = match field name j with Some (`String s) -> s | _ -> ""

let num name j =
  match field name j with
  | Some (`Int i) -> float_of_int i
  | Some (`Float f) -> f
  | Some (`Intlit s) -> Option.value (float_of_string_opt s) ~default:0.
  | _ -> 0.

let int name j = int_of_float (num name j)
let bool name j = match field name j with Some (`Bool b) -> b | _ -> false

let file_of_json j =
  match (field "url" j, field "shortName" j) with
  | Some (`String url), Some (`String short_name) ->
      Ok
        {
          url;
          short_name;
          original_name = str "originalName" j;
          mime_type = str "mimeType" j;
          size = int "size" j;
          hits = int "uncachedHits" j;
          updated_at = num "updatedAt" j;
        }
  | _ -> Error (Bad_response "file object without url/shortName")

let user_of_json j =
  match field "name" j with
  | Some (`String name) ->
      Ok
        {
          id = str "id" j;
          name;
          admin = bool "admin" j || bool "isAdmin" j;
          usage = int "usage" j;
          preferred_domain = str "preferredDomain" j;
        }
  | _ -> Error (Bad_response "user object without name")

let file_to_json f : Yojson.Safe.t =
  `Assoc
    [
      ("url", `String f.url);
      ("shortName", `String f.short_name);
      ("originalName", `String f.original_name);
      ("mimeType", `String f.mime_type);
      ("size", `Int f.size);
      ("uncachedHits", `Int f.hits);
      ("updatedAt", `Float f.updated_at);
      ("updated", `String (Util.iso8601_of_ms f.updated_at));
    ]

let user_to_json u : Yojson.Safe.t =
  `Assoc
    [
      ("id", `String u.id);
      ("name", `String u.name);
      ("admin", `Bool u.admin);
      ("usage", `Int u.usage);
      ("usageHuman", `String (Util.human_size u.usage));
      ("preferredDomain", `String u.preferred_domain);
    ]

(* ---------- Requests ---------- *)

let error_message body =
  match Yojson.Safe.from_string body with
  | j -> ( match field "message" j with Some (`String m) -> Some m | _ -> None)
  | exception Yojson.Json_error _ -> None

let reason = function
  | 400 -> "bad request"
  | 401 -> "unauthorized"
  | 403 -> "forbidden"
  | 404 -> "not found"
  | 413 -> "file too large"
  | 429 -> "too many requests"
  | s when s >= 500 -> "server error"
  | _ -> "request failed"

let ( let* ) = Result.bind

let perform t ?(auth = true) ?progress ?(body = Http.No_body) ?(output = Http.Memory)
    ?(follow_redirects = false) ?extra ?max_body meth url =
  let* headers =
    if not auth then Ok []
    else
      match t.token with
      | None -> Error No_token
      | Some tok ->
          Ok [ ("Authorization", "Bearer " ^ tok); ("Accept", "application/json") ]
  in
  let req =
    Http.make ~headers ~body ~output ~follow_redirects ?progress ?extra ?max_body meth url
  in
  match t.send req with
  | Error msg -> Error (Network msg)
  | Ok resp when resp.status >= 200 && resp.status < 300 -> Ok resp.body
  | Ok resp -> (
      let msg =
        match error_message resp.body with Some m -> m | None -> reason resp.status
      in
      match resp.status with
      | 401 -> Error (Unauthorized msg)
      | 404 -> Error (Not_found msg)
      | s -> Error (Api_error (s, msg)))

let parse_json body =
  match Yojson.Safe.from_string body with
  | j -> Ok j
  | exception Yojson.Json_error e -> Error (Bad_response e)

let me t =
  let* body = perform t "GET" (endpoint t "/v1/me" []) in
  let* j = parse_json body in
  user_of_json j

let list_files ?count t =
  let params =
    match count with Some n when n > 0 -> [ ("count", string_of_int n) ] | _ -> []
  in
  let* body = perform t "GET" (endpoint t "/v1/files" params) in
  let* j = parse_json body in
  match j with
  | `List items ->
      List.fold_right
        (fun item acc ->
          let* acc = acc in
          let* f = file_of_json item in
          Ok (f :: acc))
        items (Ok [])
  | _ -> Error (Bad_response "expected a list of files")

let file_path short_name = "/v1/file/" ^ pct_encode (normalize_short_name short_name)

let get_file t short_name =
  let* body = perform t "GET" (endpoint t (file_path short_name) []) in
  let* j = parse_json body in
  file_of_json j

let upload_params ?mime_type ?original_name path =
  let original_name =
    match original_name with Some n -> n | None -> Util.basename path
  in
  let mime_type =
    match mime_type with Some m -> Some m | None -> Mime.of_filename original_name
  in
  (match mime_type with Some m -> [ ("mimeType", m) ] | None -> [])
  @ [ ("originalName", original_name) ]

let check_readable path =
  if not (Sys.file_exists path) then
    Error (Network (Printf.sprintf "%s: no such file" path))
  else if Sys.is_directory path then
    Error (Network (Printf.sprintf "%s is a directory; only files can be uploaded" path))
  else Ok ()

let upload ?progress ?mime_type ?original_name t path =
  let* () = check_readable path in
  let params = upload_params ?mime_type ?original_name path in
  let* body =
    perform t ?progress ~body:(Http.Upload_file path) "POST"
      (endpoint t "/v1/upload" params)
  in
  let* j = parse_json body in
  file_of_json j

let replace ?progress ?mime_type ?original_name t short_name path =
  let* () = check_readable path in
  let params = upload_params ?mime_type ?original_name path in
  let* body =
    perform t ?progress ~body:(Http.Upload_file path) "PUT"
      (endpoint t (file_path short_name) params)
  in
  let* j = parse_json body in
  file_of_json j

let delete t short_name =
  let* _ = perform t "DELETE" (endpoint t (file_path short_name) []) in
  Ok ()

let set_domain t domain =
  let body = Yojson.Safe.to_string (`Assoc [ ("domain", `String domain) ]) in
  let* _ = perform t ~body:(Http.Json body) "POST" (endpoint t "/v1/domain" []) in
  Ok ()

let known_domains = [ "doggo.ninja"; "ninja.dog" ]

(* Files are public, so downloads go straight to the file URL without
   sending the token to the file host. *)
(* The first [max_bytes] bytes of a file, for previews. *)
let download_prefix t (f : file) ~max_bytes =
  perform t ~auth:false ~follow_redirects:true ~max_body:max_bytes "GET" f.url

(* With [~atomic:false] the file is written in place (readers may watch it
   grow) and removed on failure; otherwise it appears only once complete. *)
let download ?progress ?(atomic = true) t (f : file) ~dest =
  let part = if atomic then dest ^ ".part" else dest in
  let cleanup () = try Sys.remove part with Sys_error _ -> () in
  match
    perform t ~auth:false ?progress ~follow_redirects:true ~output:(Http.To_file part)
      "GET" f.url
  with
  | Error e ->
      cleanup ();
      Error e
  | Ok _ when not atomic -> Ok ()
  | Ok _ -> (
      match Sys.rename part dest with
      | () -> Ok ()
      | exception Sys_error e ->
          cleanup ();
          Error (Network e))

let upload_string ?progress ?mime_type t ~name contents =
  Util.with_temp_file contents (fun path ->
      upload ?progress ?mime_type ~original_name:name t path)

let replace_string ?progress ?mime_type t short_name ~name contents =
  Util.with_temp_file contents (fun path ->
      replace ?progress ?mime_type ~original_name:name t short_name path)

(* Case-insensitive substring search over original and short names. *)
let matches query (f : file) =
  let q = String.lowercase_ascii (String.trim query) in
  if q = "" then true
  else
    let contains hay =
      let hay = String.lowercase_ascii hay in
      let lh = String.length hay and lq = String.length q in
      let rec go i = i + lq <= lh && (String.sub hay i lq = q || go (i + 1)) in
      go 0
    in
    contains f.original_name || contains f.short_name
