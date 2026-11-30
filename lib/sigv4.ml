(* Verification of AWS Signature Version 4 requests, as sent by S3 clients
   (aws-cli, rclone, s3fs, mountpoint-s3, the SDKs). Supports the
   Authorization header and presigned URLs (X-Amz-* query parameters). *)

let ( let* ) = Result.bind

(* AWS's URI encoding: everything except A-Z a-z 0-9 - _ . ~ is
   percent-encoded; '/' is kept in paths. *)
let uri_encode ?(keep_slash = false) s =
  let b = Buffer.create (String.length s * 3) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
          Buffer.add_char b c
      | '/' when keep_slash -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents b

let uri_decode s =
  (* '+' is literal in paths; only decode %XX *)
  Util.percent_decode s

(* "a=1&b&c=%20" -> [("a","1"); ("b",""); ("c"," ")], decoded. *)
let parse_query q =
  if q = "" then []
  else
    String.split_on_char '&' q
    |> List.filter (( <> ) "")
    |> List.map (fun kv ->
        match String.index_opt kv '=' with
        | Some i ->
            ( uri_decode (String.sub kv 0 i),
              uri_decode (String.sub kv (i + 1) (String.length kv - i - 1)) )
        | None -> (uri_decode kv, ""))

let canonical_query params =
  params
  |> List.map (fun (k, v) -> (uri_encode k, uri_encode v))
  |> List.sort compare
  |> List.map (fun (k, v) -> k ^ "=" ^ v)
  |> String.concat "&"

let collapse_spaces s =
  let b = Buffer.create (String.length s) in
  let prev_space = ref false in
  String.iter
    (fun c ->
      let sp = c = ' ' || c = '\t' in
      if not (sp && !prev_space) then Buffer.add_char b (if sp then ' ' else c);
      prev_space := sp)
    (String.trim s);
  Buffer.contents b

type request = {
  meth : string;
  raw_path : string;  (** as sent, still percent-encoded *)
  query : (string * string) list;  (** decoded *)
  headers : (string * string) list;  (** lower-case names *)
}

let header (r : request) name = List.assoc_opt name r.headers

type credentials = { access_key : string; secret_key : string }

let signing_key ~secret ~date ~region ~service =
  let h = Sha256.hmac in
  h ~key:(h ~key:(h ~key:(h ~key:("AWS4" ^ secret) date) region) service) "aws4_request"

let signature ~secret ~amz_date ~scope ~canonical_request =
  let date, region, service =
    match String.split_on_char '/' scope with
    | d :: r :: s :: _ -> (d, r, s)
    | _ -> ("", "", "")
  in
  let string_to_sign =
    String.concat "\n"
      [
        "AWS4-HMAC-SHA256";
        amz_date;
        scope;
        Sha256.to_hex (Sha256.digest canonical_request);
      ]
  in
  Sha256.to_hex
    (Sha256.hmac ~key:(signing_key ~secret ~date ~region ~service) string_to_sign)

let canonical_request (r : request) ~uri ~query ~signed_headers ~payload =
  let headers =
    List.map
      (fun h -> h ^ ":" ^ collapse_spaces (Option.value (header r h) ~default:"") ^ "\n")
      signed_headers
  in
  String.concat "\n"
    [
      r.meth;
      uri;
      canonical_query query;
      String.concat "" headers;
      String.concat ";" signed_headers;
      payload;
    ]

let constant_time_equal a b =
  String.length a = String.length b
  &&
  let d = ref 0 in
  String.iteri (fun i c -> d := !d lor (Char.code c lxor Char.code b.[i])) a;
  !d = 0

(* Clients disagree slightly about path encoding, so accept the canonical
   (decoded, then AWS-encoded) form and the raw form as sent. *)
let candidate_uris (r : request) =
  let canonical = uri_encode ~keep_slash:true (uri_decode r.raw_path) in
  let canonical = if canonical = "" then "/" else canonical in
  if canonical = r.raw_path then [ canonical ] else [ canonical; r.raw_path ]

type auth = {
  access_key : string;
  scope : string;
  signed_headers : string list;
  signature : string;
  amz_date : string;
  payload : string;
  query : (string * string) list;  (** query parameters covered by the signature *)
}

let parse_kv_list s =
  String.split_on_char ',' s
  |> List.filter_map (fun part ->
      match String.index_opt part '=' with
      | Some i ->
          Some
            ( String.trim (String.sub part 0 i),
              String.trim (String.sub part (i + 1) (String.length part - i - 1)) )
      | None -> None)

let split_credential c =
  match String.index_opt c '/' with
  | Some i -> Ok (String.sub c 0 i, String.sub c (i + 1) (String.length c - i - 1))
  | None -> Error "malformed credential"

let from_header (r : request) =
  match header r "authorization" with
  | None -> None
  | Some a ->
      let prefix = "AWS4-HMAC-SHA256 " in
      Some
        (if not (Util.starts_with ~prefix a) then
           Error "unsupported authorization scheme (only AWS Signature V4 is supported)"
         else
           let kv = parse_kv_list (String.sub a (String.length prefix) (String.length a - String.length prefix)) in
           match
             (List.assoc_opt "Credential" kv, List.assoc_opt "SignedHeaders" kv,
              List.assoc_opt "Signature" kv)
           with
           | Some cred, Some sh, Some signature ->
               let* access_key, scope = split_credential cred in
               let amz_date =
                 match header r "x-amz-date" with Some d -> d | None -> Option.value (header r "date") ~default:""
               in
               Ok
                 {
                   access_key;
                   scope;
                   signed_headers = String.split_on_char ';' sh;
                   signature;
                   amz_date;
                   payload =
                     Option.value (header r "x-amz-content-sha256") ~default:"UNSIGNED-PAYLOAD";
                   query = r.query;
                 }
           | _ -> Error "incomplete Authorization header")
[@@ocamlformat "disable"]

let from_query (r : request) =
  match List.assoc_opt "X-Amz-Algorithm" r.query with
  | None -> None
  | Some alg ->
      Some
        (if alg <> "AWS4-HMAC-SHA256" then Error "unsupported X-Amz-Algorithm"
         else
           let q k = List.assoc_opt k r.query in
           match (q "X-Amz-Credential", q "X-Amz-SignedHeaders", q "X-Amz-Signature", q "X-Amz-Date") with
           | Some cred, Some sh, Some signature, Some amz_date ->
               let* access_key, scope = split_credential cred in
               let* () =
                 match (q "X-Amz-Expires", Util.iso_basic_to_epoch amz_date) with
                 | Some e, Some t -> (
                     match float_of_string_opt e with
                     | Some e when Unix.gettimeofday () > t +. e -> Error "presigned URL has expired"
                     | _ -> Ok ())
                 | _ -> Ok ()
               in
               Ok
                 {
                   access_key;
                   scope;
                   signed_headers = String.split_on_char ';' sh;
                   signature;
                   amz_date;
                   payload = "UNSIGNED-PAYLOAD";
                   query = List.filter (fun (k, _) -> k <> "X-Amz-Signature") r.query;
                 }
           | _ -> Error "incomplete presigned URL")
[@@ocamlformat "disable"]

type failure = Missing | Invalid_access_key | Bad_signature | Malformed of string

let verify (creds : credentials) (r : request) =
  match match from_header r with Some a -> Some a | None -> from_query r with
  | None -> Error Missing
  | Some (Error e) -> Error (Malformed e)
  | Some (Ok a) ->
      if a.access_key <> creds.access_key then Error Invalid_access_key
      else
        let ok uri =
          let canonical_request =
            canonical_request r ~uri ~query:a.query ~signed_headers:a.signed_headers
              ~payload:a.payload
          in
          constant_time_equal
            (signature ~secret:creds.secret_key ~amz_date:a.amz_date ~scope:a.scope
               ~canonical_request)
            a.signature
        in
        if List.exists ok (candidate_uris r) then Ok a else Error Bad_signature
