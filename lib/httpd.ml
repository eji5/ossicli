(* A small HTTP/1.1 server, just enough for the local S3 gateway: a thread
   per connection, keep-alive, Content-Length and chunked request bodies,
   Expect: 100-continue, and AWS "aws-chunked" streaming uploads. *)

exception Bad_request of string

type request = {
  meth : string;
  path : string;  (** raw, percent-encoded *)
  query : string;  (** raw, without the '?' *)
  version : string;
  headers : (string * string) list;  (** lower-case names *)
  ic : in_channel;
  oc : out_channel;
  mutable continued : bool;
  mutable body_done : bool;
  mutable must_close : bool;
  mutable status : int;  (** of the response, for logging *)
  mutable sent : int;  (** response body bytes, for logging *)
}

let header r name = List.assoc_opt name r.headers

let contains ~sub s =
  let ls = String.length s and lsub = String.length sub in
  let rec go i = i + lsub <= ls && (String.sub s i lsub = sub || go (i + 1)) in
  go 0

let strip_cr l =
  let n = String.length l in
  if n > 0 && l.[n - 1] = '\r' then String.sub l 0 (n - 1) else l

let read_line ic = strip_cr (input_line ic)

let rec read_request ic oc =
  match read_line ic with
  | exception End_of_file -> None
  | "" -> read_request ic oc
  | line -> (
      match String.split_on_char ' ' line with
      | [ meth; target; version ] ->
          let rec headers acc n =
            if n > 200 then raise (Bad_request "too many headers");
            match read_line ic with
            | "" -> List.rev acc
            | l -> (
                match String.index_opt l ':' with
                | Some i ->
                    let k = String.lowercase_ascii (String.trim (String.sub l 0 i)) in
                    let v = String.trim (String.sub l (i + 1) (String.length l - i - 1)) in
                    headers ((k, v) :: acc) (n + 1)
                | None -> raise (Bad_request "malformed header"))
          in
          let headers = headers [] 0 in
          let path, query =
            match String.index_opt target '?' with
            | Some i -> (String.sub target 0 i, String.sub target (i + 1) (String.length target - i - 1))
            | None -> (target, "")
          in
          let has_body =
            List.mem_assoc "transfer-encoding" headers
            ||
            match List.assoc_opt "content-length" headers with
            | Some l -> String.trim l <> "0"
            | None -> false
          in
          Some
            { meth; path; query; version; headers; ic; oc; continued = false;
              body_done = not has_body; must_close = false; status = 0; sent = 0 }
      | _ -> raise (Bad_request "malformed request line"))
[@@ocamlformat "disable"]

(* ---------- Request bodies ---------- *)

let send_continue r =
  if not r.continued then (
    r.continued <- true;
    match header r "expect" with
    | Some e when String.lowercase_ascii e = "100-continue" ->
        output_string r.oc "HTTP/1.1 100 Continue\r\n\r\n";
        flush r.oc
    | _ -> ())

type source = bytes -> int -> int -> int

let parse_chunk_size line =
  let s =
    match String.index_opt line ';' with Some i -> String.sub line 0 i | None -> line
  in
  match int_of_string_opt ("0x" ^ String.trim s) with
  | Some n when n >= 0 -> n
  | _ -> raise (Bad_request "bad chunk size")

(* Transport-level body: Content-Length or chunked transfer encoding. *)
let transport_source r : source =
  send_continue r;
  let chunked =
    match header r "transfer-encoding" with
    | Some te -> contains ~sub:"chunked" (String.lowercase_ascii te)
    | None -> false
  in
  if chunked then
    let remaining = ref 0 and finished = ref false in
    fun buf off len ->
      if !finished then 0
      else (
        (if !remaining = 0 then
           let size = parse_chunk_size (read_line r.ic) in
           if size = 0 then (
             let rec trailers () =
               match read_line r.ic with "" -> () | _ -> trailers ()
             in
             trailers ();
             finished := true)
           else remaining := size);
        if !finished then 0
        else
          let n = input r.ic buf off (min len !remaining) in
          if n = 0 then raise End_of_file;
          remaining := !remaining - n;
          if !remaining = 0 then ignore (read_line r.ic);
          n)
  else
    let remaining =
      ref
        (match header r "content-length" with
        | Some l -> (
            match int_of_string_opt (String.trim l) with Some n -> n | None -> 0)
        | None -> 0)
    in
    fun buf off len ->
      if !remaining <= 0 then 0
      else
        let n = input r.ic buf off (min len !remaining) in
        if n = 0 then raise End_of_file;
        remaining := !remaining - n;
        n

(* Buffered reader over a source, for line-oriented framing. *)
module Reader = struct
  type t = { src : source; buf : bytes; mutable pos : int; mutable len : int }

  let create src = { src; buf = Bytes.create 65536; pos = 0; len = 0 }

  let refill t =
    if t.pos >= t.len then (
      t.len <- t.src t.buf 0 (Bytes.length t.buf);
      t.pos <- 0)

  let read t dst off len =
    refill t;
    if t.pos >= t.len then 0
    else
      let n = min len (t.len - t.pos) in
      Bytes.blit t.buf t.pos dst off n;
      t.pos <- t.pos + n;
      n

  let input_line t =
    let b = Buffer.create 128 in
    let rec go () =
      refill t;
      if t.pos >= t.len then (if Buffer.length b = 0 then raise End_of_file)
      else
        let c = Bytes.get t.buf t.pos in
        t.pos <- t.pos + 1;
        if c <> '\n' then (
          Buffer.add_char b c;
          go ())
    in
    go ();
    strip_cr (Buffer.contents b)
end

(* "aws-chunked" (STREAMING-* payloads): "<hex>;chunk-signature=..\r\n<data>\r\n"
   ... "0;...\r\n" then optional trailers such as x-amz-checksum-crc32. Chunk
   signatures aren't re-verified: the request itself is authenticated. *)
let aws_chunked_source (inner : source) : source =
  let rd = Reader.create inner in
  let remaining = ref 0 and finished = ref false in
  fun buf off len ->
    if !finished then 0
    else (
      (if !remaining = 0 then
         let size = parse_chunk_size (Reader.input_line rd) in
         if size = 0 then (
           (try
              let rec trailers () =
                match Reader.input_line rd with "" -> () | _ -> trailers ()
              in
              trailers ()
            with End_of_file -> ());
           finished := true)
         else remaining := size);
      if !finished then 0
      else
        let n = Reader.read rd buf off (min len !remaining) in
        if n = 0 then raise End_of_file;
        remaining := !remaining - n;
        if !remaining = 0 then ignore (try Reader.input_line rd with End_of_file -> "");
        n)

let is_aws_chunked r =
  (match header r "x-amz-content-sha256" with
    | Some v -> Util.starts_with ~prefix:"STREAMING-" v
    | None -> false)
  ||
  match header r "content-encoding" with
  | Some e -> contains ~sub:"aws-chunked" (String.lowercase_ascii e)
  | None -> false

let body_source r =
  let t = transport_source r in
  let src = if is_aws_chunked r then aws_chunked_source t else t in
  fun buf off len ->
    let n = src buf off len in
    if n = 0 then r.body_done <- true;
    n

(* Write the decoded body to [path] (mode 0600); returns its size. *)
let body_to_file r path =
  let src = body_source r in
  let fd = Unix.openfile path [ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o600 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      let buf = Bytes.create 65536 in
      let rec go total =
        match src buf 0 65536 with
        | 0 -> total
        | n ->
            let rec write off =
              if off < n then write (off + Unix.write fd buf off (n - off))
            in
            write 0;
            go (total + n)
      in
      go 0)

let body_to_string ?(max = 4 * 1024 * 1024) r =
  let src = body_source r in
  let b = Buffer.create 1024 and buf = Bytes.create 65536 in
  let rec go () =
    match src buf 0 65536 with
    | 0 -> Buffer.contents b
    | n ->
        Buffer.add_subbytes b buf 0 n;
        if Buffer.length b > max then raise (Bad_request "request body too large");
        go ()
  in
  go ()

(* Discard an unread body so the connection can be reused. *)
let drain r =
  if not r.body_done then
    if r.continued || header r "expect" = None then
      try
        let src = body_source r and buf = Bytes.create 65536 in
        while src buf 0 65536 > 0 do
          ()
        done
      with _ -> r.must_close <- true
    else
      (* we never sent 100-continue: the client will not send the body *)
      r.must_close <- true

(* ---------- Responses ---------- *)

let reason = function
  | 100 -> "Continue"
  | 200 -> "OK"
  | 204 -> "No Content"
  | 206 -> "Partial Content"
  | 304 -> "Not Modified"
  | 400 -> "Bad Request"
  | 403 -> "Forbidden"
  | 404 -> "Not Found"
  | 405 -> "Method Not Allowed"
  | 409 -> "Conflict"
  | 411 -> "Length Required"
  | 412 -> "Precondition Failed"
  | 416 -> "Range Not Satisfiable"
  | 500 -> "Internal Server Error"
  | 501 -> "Not Implemented"
  | 502 -> "Bad Gateway"
  | 503 -> "Service Unavailable"
  | _ -> "Unknown"

let keep_alive r =
  (not r.must_close) && r.version = "HTTP/1.1"
  &&
  match header r "connection" with
  | Some c -> String.lowercase_ascii c <> "close"
  | None -> true

let send_headers r ~status ?(headers = []) ~length () =
  r.status <- status;
  (* A body we never read (e.g. after an auth error) makes reuse unsafe. *)
  if (not r.body_done) && (not r.continued) && header r "expect" <> None then
    r.must_close <- true;
  let b = Buffer.create 256 in
  Buffer.add_string b (Printf.sprintf "HTTP/1.1 %d %s\r\n" status (reason status));
  List.iter (fun (k, v) -> Buffer.add_string b (Printf.sprintf "%s: %s\r\n" k v)) headers;
  Buffer.add_string b (Printf.sprintf "Content-Length: %d\r\n" length);
  Buffer.add_string b
    (Printf.sprintf "Date: %s\r\n" (Util.http_date (Unix.gettimeofday ())));
  Buffer.add_string b "Server: ossicli\r\n";
  Buffer.add_string b
    (Printf.sprintf "Connection: %s\r\n\r\n"
       (if keep_alive r then "keep-alive" else "close"));
  output_string r.oc (Buffer.contents b)

let respond r ~status ?headers ?(body = "") () =
  send_headers r ~status ?headers ~length:(String.length body) ();
  if r.meth <> "HEAD" then (
    output_string r.oc body;
    r.sent <- String.length body);
  flush r.oc

let write_body r bytes off len =
  output r.oc bytes off len;
  r.sent <- r.sent + len

(* ---------- Server ---------- *)

let parse_listen s =
  let host, port =
    if String.length s > 0 && s.[0] = '[' then
      match String.index_opt s ']' with
      | Some i ->
          let rest = String.sub s (i + 1) (String.length s - i - 1) in
          ( String.sub s 1 (i - 1),
            if Util.starts_with ~prefix:":" rest then
              String.sub rest 1 (String.length rest - 1)
            else "" )
      | None -> (s, "")
    else
      match String.rindex_opt s ':' with
      | Some i -> (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1))
      | None -> (s, "")
  in
  let host = if host = "" || host = "localhost" then "127.0.0.1" else host in
  match (Unix.inet_addr_of_string host, int_of_string_opt port) with
  | addr, Some p when p > 0 && p < 65536 -> Ok (addr, p)
  | _, _ -> Error (Printf.sprintf "invalid listen address %S (expected HOST:PORT)" s)
  | exception Failure _ ->
      Error (Printf.sprintf "invalid host %S (use an IP address)" host)

let is_loopback addr =
  let s = Unix.string_of_inet_addr addr in
  Util.starts_with ~prefix:"127." s || s = "::1"

let connection handler fd =
  let ic = Unix.in_channel_of_descr fd and oc = Unix.out_channel_of_descr fd in
  set_binary_mode_in ic true;
  set_binary_mode_out oc true;
  let rec loop () =
    match read_request ic oc with
    | None -> ()
    | Some r ->
        (try handler r with
        | Bad_request msg -> (
            r.must_close <- true;
            try respond r ~status:400 ~body:msg () with _ -> ())
        | (Sys_error _ | Unix.Unix_error _ | End_of_file) as e -> raise e
        | e -> (
            r.must_close <- true;
            try respond r ~status:500 ~body:(Printexc.to_string e) () with _ -> ()));
        drain r;
        if keep_alive r then loop ()
  in
  (try loop () with
  | Bad_request msg -> (
      try
        output_string oc
          (Printf.sprintf
             "HTTP/1.1 400 Bad Request\r\n\
              Content-Length: %d\r\n\
              Connection: close\r\n\
              \r\n\
              %s"
             (String.length msg) msg);
        flush oc
      with _ -> ())
  | End_of_file | Sys_error _ | Unix.Unix_error _ -> ());
  (try flush oc with _ -> ());
  try Unix.close fd with Unix.Unix_error _ -> ()

(* Bind, call [ready], then serve forever. *)
let serve ~addr ~port ~ready handler =
  let domain = Unix.domain_of_sockaddr (Unix.ADDR_INET (addr, port)) in
  match Unix.socket ~cloexec:true domain Unix.SOCK_STREAM 0 with
  | exception Unix.Unix_error (e, _, _) -> Error (Unix.error_message e)
  | sock -> (
      Unix.setsockopt sock Unix.SO_REUSEADDR true;
      match
        Unix.bind sock (Unix.ADDR_INET (addr, port));
        Unix.listen sock 64
      with
      | exception Unix.Unix_error (e, _, _) ->
          Unix.close sock;
          Error
            (Printf.sprintf "cannot listen on %s:%d: %s"
               (Unix.string_of_inet_addr addr)
               port (Unix.error_message e))
      | () ->
          let actual_port =
            match Unix.getsockname sock with Unix.ADDR_INET (_, p) -> p | _ -> port
          in
          ready actual_port;
          let rec accept () =
            match Unix.accept ~cloexec:true sock with
            | fd, _ ->
                (try Unix.setsockopt fd Unix.TCP_NODELAY true
                 with Unix.Unix_error _ -> ());
                ignore (Thread.create (connection handler) fd);
                accept ()
            | exception Unix.Unix_error (Unix.EINTR, _, _) -> accept ()
          in
          accept ())
