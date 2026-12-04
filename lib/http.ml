(* HTTP transport.

   ossicli delegates HTTP to the [curl] executable, the same approach opam takes.
   curl ships with macOS, Windows 10+ and virtually every Linux distribution,
   and it uses the operating system's TLS trust store and proxy settings.
   This keeps the ossicli binary free of C dependencies, so it is easy to link
   statically.

   Secrets never appear on curl's command line, where other users could see
   them via `ps`. The whole request, headers included, goes to curl as a
   config file on its stdin ([--config -]). *)

type body =
  | No_body
  | Json of string
  | Upload_file of string  (** stream the file at this path as the raw body *)

type output = Memory | To_file of string

type request = {
  meth : string;
  url : string;
  headers : (string * string) list;
  body : body;
  output : output;
  follow_redirects : bool;
  progress : (float -> unit) option;  (** called with 0.0 .. 100.0 *)
  extra : (string * string) list;  (** additional curl options, e.g. ["range", "0-99"] *)
  max_body : int option;
      (** read at most this many bytes of the body, even if the server ignores Range
          requests ([Memory] output only) *)
}

type response = { status : int; body : string }

(* Anything that can perform a request; tests substitute a fake. *)
type send = request -> (response, string) result

let make ?(headers = []) ?(body = No_body) ?(output = Memory) ?(follow_redirects = false)
    ?progress ?(extra = []) ?max_body meth url =
  { meth; url; headers; body; output; follow_redirects; progress; extra; max_body }

let curl_program () = Option.value (Util.getenv "OSSICLI_CURL") ~default:"curl"

(* Quote a value for a curl config file. *)
let quote s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let has_newline s = String.contains s '\n' || String.contains s '\r'

let config_of_request (r : request) =
  let b = Buffer.create 512 in
  let flag k = Buffer.add_string b (k ^ "\n") in
  let opt k v = Buffer.add_string b (Printf.sprintf "%s = %s\n" k (quote v)) in
  flag (if r.progress <> None then "progress-bar" else "silent");
  flag "show-error";
  opt "url" r.url;
  opt "proto" "=https,http";
  opt "connect-timeout" "20";
  opt "user-agent" ("ossicli/" ^ Version.v);
  if r.follow_redirects then (
    flag "location";
    opt "proto-redir" "=https,http");
  (match (r.meth, r.body) with
  | "GET", No_body | "POST", Json _ | "PUT", Upload_file _ -> ()
  | m, _ -> opt "request" m);
  List.iter (fun (k, v) -> opt "header" (k ^ ": " ^ v)) r.headers;
  (match r.body with
  | No_body -> ()
  | Json s ->
      opt "header" "Content-Type: application/json";
      opt "data-raw" s
  | Upload_file path ->
      opt "header" "Expect:";
      (* Pat rejects uploads (415) unless they're declared as raw bytes; the
         real type goes in the mimeType query parameter. *)
      opt "header" "Content-Type: application/octet-stream";
      opt "upload-file" path);
  List.iter (fun (k, v) -> opt k v) r.extra;
  (match r.max_body with
  | Some n ->
      (* Fail on HTTP errors so a truncated error page is never mistaken for
         content, and ask for just the prefix when the server supports it. *)
      flag "fail";
      opt "range" (Printf.sprintf "0-%d" (n - 1))
  | None -> ());
  (match r.output with Memory -> () | To_file p -> opt "output" p);
  opt "write-out" "\n%{http_code}";
  Buffer.contents b

(* Find the most recent "NN.N%" in curl's progress-bar output. *)
let parse_progress s =
  match String.rindex_opt s '%' with
  | None -> None
  | Some i ->
      let j = ref (i - 1) in
      while !j >= 0 && match s.[!j] with '0' .. '9' | '.' -> true | _ -> false do
        decr j
      done;
      let num = String.sub s (!j + 1) (i - !j - 1) in
      float_of_string_opt num

(* Extract curl's own error lines ("curl: (6) Could not resolve host: x"). *)
let curl_error stderr =
  let lines =
    String.split_on_char '\n' stderr
    |> List.concat_map (String.split_on_char '\r')
    |> List.map String.trim
    |> List.filter (fun l -> Util.starts_with ~prefix:"curl:" l)
  in
  match lines with
  | [] -> None
  | l :: _ ->
      let l = String.sub l 5 (String.length l - 5) |> String.trim in
      (* drop the "(6) " exit-code prefix *)
      let l =
        if String.length l > 0 && l.[0] = '(' then
          match String.index_opt l ')' with
          | Some k -> String.trim (String.sub l (k + 1) (String.length l - k - 1))
          | None -> l
        else l
      in
      Some l

let validate (r : request) =
  if has_newline r.url then Error "invalid URL"
  else if List.exists (fun (k, v) -> has_newline k || has_newline v) r.extra then
    Error "invalid curl option"
  else if List.exists (fun (k, v) -> has_newline k || has_newline v) r.headers then
    Error "invalid header value (contains a newline)"
  else Ok ()

let curl : send =
 fun r ->
  let open Util in
  let* () = validate r in
  let prog = curl_program () in
  let last_pct = ref (-1.) in
  let on_stderr_chunk =
    Option.map
      (fun f chunk ->
        match parse_progress chunk with
        | Some p when p <> !last_pct ->
            last_pct := p;
            f p
        | _ -> ())
      r.progress
  in
  match
    (* Read a little past the limit: a complete response also carries the
       "\n<status>" write-out, which must not be mistaken for truncation. *)
    run_capture ?on_stderr_chunk
      ?max_stdout:(Option.map (fun n -> n + 16) r.max_body)
      ~input:(config_of_request r) prog [ "--config"; "-" ]
  with
  | Error `Not_found ->
      Error
        "curl was not found on your PATH. Install curl (or set OSSICLI_CURL to its \
         location) and try again."
  | Error (`Msg e) -> Error (Printf.sprintf "could not start curl: %s" e)
  | Ok { truncated = true; stdout; _ } ->
      let n = Option.value r.max_body ~default:(String.length stdout) in
      Ok { status = 200; body = String.sub stdout 0 (min n (String.length stdout)) }
  | Ok { status = Unix.WEXITED 22; stderr; _ } when r.max_body <> None ->
      (* --fail: "The requested URL returned error: 404" *)
      let code =
        String.split_on_char ' ' (String.trim stderr)
        |> List.rev
        |> List.find_map (fun w -> int_of_string_opt (String.trim w))
      in
      Ok { status = Option.value code ~default:400; body = "" }
  | Ok { status = Unix.WEXITED 0; stdout = out; _ } -> (
      match String.rindex_opt out '\n' with
      | None -> Error "unexpected output from curl"
      | Some i -> (
          let code = String.sub out (i + 1) (String.length out - i - 1) in
          match int_of_string_opt (String.trim code) with
          | Some status -> Ok { status; body = String.sub out 0 i }
          | None -> Error "unexpected output from curl"))
  | Ok { status = Unix.WEXITED n; stderr; _ } ->
      let msg =
        match curl_error stderr with
        | Some m -> m
        | None -> Printf.sprintf "curl failed with exit code %d" n
      in
      Error ("network error: " ^ msg)
  | Ok _ -> Error "curl was interrupted"
