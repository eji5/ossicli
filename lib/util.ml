(* Small portable helpers shared by every mode. *)

let ( let* ) = Result.bind

let getenv name =
  match Sys.getenv_opt name with
  | None -> None
  | Some v -> ( match String.trim v with "" -> None | _ -> Some v)

let is_tty fd = try Unix.isatty fd with Unix.Unix_error _ -> false

let home () =
  let from_env = if Sys.win32 then getenv "USERPROFILE" else getenv "HOME" in
  match from_env with
  | Some h -> h
  | None -> (
      try (Unix.getpwuid (Unix.getuid ())).Unix.pw_dir
      with Not_found | Unix.Unix_error _ -> ".")

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with ~suffix s =
  let ls = String.length s and lx = String.length suffix in
  ls >= lx && String.sub s (ls - lx) lx = suffix

let replace_all ~sub ~by s =
  let n = String.length s and m = String.length sub in
  if m = 0 then s
  else
    let b = Buffer.create n in
    let rec go i =
      if i > n - m then Buffer.add_string b (String.sub s i (n - i))
      else if String.sub s i m = sub then (
        Buffer.add_string b by;
        go (i + m))
      else (
        Buffer.add_char b s.[i];
        go (i + 1))
    in
    go 0;
    Buffer.contents b

let expand_tilde p =
  if p = "~" then home ()
  else if starts_with ~prefix:"~/" p || (Sys.win32 && starts_with ~prefix:"~\\" p) then
    Filename.concat (home ()) (String.sub p 2 (String.length p - 2))
  else p

(* Expand $VAR, ${VAR} and $(getconf NAME) in configured paths. The last form
   is what agenix's Home Manager module uses for its secrets directory on
   macOS ("$(getconf DARWIN_USER_TEMP_DIR)/agenix"). *)
let expand_vars s =
  let n = String.length s in
  let b = Buffer.create n in
  let getconf name =
    match Unix.open_process_args_in "getconf" [| "getconf"; name |] with
    | exception Unix.Unix_error _ -> ""
    | ic ->
        let v = try String.trim (input_line ic) with End_of_file -> "" in
        ignore (Unix.close_process_in ic);
        (* DARWIN_USER_TEMP_DIR has a trailing slash *)
        if ends_with ~suffix:"/" v then String.sub v 0 (String.length v - 1) else v
  in
  let is_var_char c =
    match c with 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false
  in
  let rec go i =
    if i < n then
      if s.[i] = '$' && i + 1 < n then (
        match s.[i + 1] with
        | '{' -> (
            match String.index_from_opt s (i + 2) '}' with
            | Some j ->
                let name = String.sub s (i + 2) (j - i - 2) in
                Buffer.add_string b (Option.value (Sys.getenv_opt name) ~default:"");
                go (j + 1)
            | None ->
                Buffer.add_char b '$';
                go (i + 1))
        | '(' -> (
            match String.index_from_opt s (i + 2) ')' with
            | Some j -> (
                let cmd = String.trim (String.sub s (i + 2) (j - i - 2)) in
                match String.split_on_char ' ' cmd |> List.filter (( <> ) "") with
                | [ "getconf"; name ] ->
                    Buffer.add_string b (getconf name);
                    go (j + 1)
                | _ ->
                    Buffer.add_string b (String.sub s i (j - i + 1));
                    go (j + 1))
            | None ->
                Buffer.add_char b '$';
                go (i + 1))
        | c when is_var_char c ->
            let j = ref (i + 1) in
            while !j < n && is_var_char s.[!j] do
              incr j
            done;
            let name = String.sub s (i + 1) (!j - i - 1) in
            Buffer.add_string b (Option.value (Sys.getenv_opt name) ~default:"");
            go !j
        | _ ->
            Buffer.add_char b '$';
            go (i + 1))
      else (
        Buffer.add_char b s.[i];
        go (i + 1))
  in
  go 0;
  Buffer.contents b

let expand_path p = expand_tilde (expand_vars p)

(* Like [Filename.basename], but also splits on '/' on Windows. *)
let basename p =
  let p = Filename.basename p in
  match String.rindex_opt p '/' with
  | Some i -> String.sub p (i + 1) (String.length p - i - 1)
  | None -> p

(* ---------- Formatting ---------- *)

let human_size n =
  if n < 1024 then Printf.sprintf "%d B" n
  else
    let units = [| "KiB"; "MiB"; "GiB"; "TiB"; "PiB" |] in
    let rec go v i =
      if v >= 1024. && i < Array.length units - 1 then go (v /. 1024.) (i + 1) else (v, i)
    in
    let v, i = go (float_of_int n /. 1024.) 0 in
    if v < 10. then Printf.sprintf "%.1f %s" v units.(i)
    else Printf.sprintf "%.0f %s" v units.(i)

(* Pat timestamps are JavaScript timestamps: milliseconds since the epoch. *)
let iso8601_of_ms ms =
  let t = Unix.gmtime (ms /. 1000.) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ" (t.tm_year + 1900) (t.tm_mon + 1)
    t.tm_mday t.tm_hour t.tm_min t.tm_sec

(* Days since 1970-01-01 for a proleptic Gregorian date (H. Hinnant). *)
let days_from_civil y m d =
  let y = if m <= 2 then y - 1 else y in
  let era = (if y >= 0 then y else y - 399) / 400 in
  let yoe = y - (era * 400) in
  let mp = (m + 9) mod 12 in
  let doy = (((153 * mp) + 2) / 5) + d - 1 in
  let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
  (era * 146097) + doe - 719468

(* "20130524T000000Z" (as used by AWS SigV4) -> seconds since the epoch. *)
let iso_basic_to_epoch s =
  try
    Scanf.sscanf s "%4d%2d%2dT%2d%2d%2dZ%!" (fun y mo d h mi se ->
        Some
          (float_of_int ((days_from_civil y mo d * 86400) + (h * 3600) + (mi * 60) + se)))
  with Scanf.Scan_failure _ | Failure _ | End_of_file -> None

(* RFC 7231 date, e.g. "Mon, 30 Nov 2026 06:12:00 GMT". *)
let http_date t =
  let tm = Unix.gmtime t in
  let days = [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |] in
  let months =
    [|
      "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec";
    |]
  in
  Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d GMT" days.(tm.tm_wday) tm.tm_mday
    months.(tm.tm_mon) (tm.tm_year + 1900) tm.tm_hour tm.tm_min tm.tm_sec

(* ISO 8601 with milliseconds, as S3 XML uses: "2026-11-30T06:12:00.000Z". *)
let iso8601_ms t =
  let tm = Unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" (tm.tm_year + 1900) (tm.tm_mon + 1)
    tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec
    (int_of_float ((t -. Float.of_int (int_of_float t)) *. 1000.))

let local_date_of_ms ms =
  let t = Unix.localtime (ms /. 1000.) in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d" (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday
    t.tm_hour t.tm_min

let relative_time_of_ms ?(now = Unix.gettimeofday ()) ms =
  let d = now -. (ms /. 1000.) in
  if d < 0. then local_date_of_ms ms
  else if d < 60. then "just now"
  else if d < 3600. then Printf.sprintf "%.0fm ago" (d /. 60.)
  else if d < 86400. then Printf.sprintf "%.0fh ago" (d /. 3600.)
  else if d < 86400. *. 30. then Printf.sprintf "%.0fd ago" (d /. 86400.)
  else String.sub (local_date_of_ms ms) 0 10

(* Make arbitrary (server-provided) text safe to print in a terminal: replace
   control characters and invalid UTF-8 so file names cannot inject escape
   sequences. *)
let sanitize s =
  let b = Buffer.create (String.length s) in
  Uutf.String.fold_utf_8
    (fun () _ -> function
      | `Malformed _ -> Buffer.add_utf_8_uchar b Uchar.rep
      | `Uchar u ->
          let c = Uchar.to_int u in
          if c < 0x20 || c = 0x7f || (c >= 0x80 && c < 0xa0) then Buffer.add_char b '?'
          else if (c >= 0x202a && c <= 0x202e) || (c >= 0x2066 && c <= 0x2069) then
            (* bidi overrides *)
            Buffer.add_char b '?'
          else Buffer.add_utf_8_uchar b u)
    () s;
  Buffer.contents b

(* ---------- Files ---------- *)

let read_file path =
  match In_channel.with_open_bin path In_channel.input_all with
  | s -> Ok s
  | exception Sys_error e -> Error e

let rec mkdir_p ?(perm = 0o755) dir =
  if dir = "" || dir = "." || dir = Filename.dirname dir || Sys.file_exists dir then Ok ()
  else
    let* () = mkdir_p (Filename.dirname dir) in
    match Unix.mkdir dir perm with
    | () -> Ok ()
    | exception Unix.Unix_error (Unix.EEXIST, _, _) -> Ok ()
    | exception Unix.Unix_error (e, _, _) ->
        Error (Printf.sprintf "cannot create directory %s: %s" dir (Unix.error_message e))

(* Write [contents] to [path] atomically, readable only by the owner. *)
let write_file_private path contents =
  let tmp = Printf.sprintf "%s.tmp.%d" path (Unix.getpid ()) in
  match Unix.openfile tmp [ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o600 with
  | exception Unix.Unix_error (e, _, _) ->
      Error (Printf.sprintf "cannot write %s: %s" tmp (Unix.error_message e))
  | fd -> (
      let result =
        try
          if not Sys.win32 then Unix.fchmod fd 0o600;
          let len = String.length contents in
          let rec go off =
            if off < len then go (off + Unix.write_substring fd contents off (len - off))
          in
          go 0;
          (try Unix.fsync fd with Unix.Unix_error _ -> ());
          Ok ()
        with Unix.Unix_error (e, _, _) -> Error (Unix.error_message e)
      in
      Unix.close fd;
      match result with
      | Error e ->
          (try Sys.remove tmp with Sys_error _ -> ());
          Error (Printf.sprintf "cannot write %s: %s" path e)
      | Ok () -> (
          match Sys.rename tmp path with
          | () -> Ok ()
          | exception Sys_error e ->
              (try Sys.remove tmp with Sys_error _ -> ());
              Error e))

(* A private (0600) temporary file holding [contents]; removed after [f]. *)
let with_temp_file ?(suffix = "") contents f =
  let path = Filename.temp_file "ossicli-" suffix in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () ->
      Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc contents);
      f path)

let random_bytes n =
  match
    In_channel.with_open_bin "/dev/urandom" (fun ic ->
        In_channel.really_input_string ic n)
  with
  | Some s -> s
  | None | (exception Sys_error _) ->
      (* Windows: the runtime's self-initialised generator (seeded from the OS). *)
      let st = Random.State.make_self_init () in
      String.init n (fun _ -> Char.chr (Random.State.int st 256))

let random_token ?(alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789") n =
  let bytes = random_bytes n in
  String.init n (fun i -> alphabet.[Char.code bytes.[i] mod String.length alphabet])

(* ---------- Base64 (RFC 4648) ---------- *)

let b64_alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64_encode s =
  let n = String.length s in
  let b = Buffer.create ((n + 2) / 3 * 4) in
  let get i = if i < n then Char.code s.[i] else 0 in
  let rec go i =
    if i < n then (
      let x = (get i lsl 16) lor (get (i + 1) lsl 8) lor get (i + 2) in
      Buffer.add_char b b64_alphabet.[(x lsr 18) land 63];
      Buffer.add_char b b64_alphabet.[(x lsr 12) land 63];
      Buffer.add_char b (if i + 1 < n then b64_alphabet.[(x lsr 6) land 63] else '=');
      Buffer.add_char b (if i + 2 < n then b64_alphabet.[x land 63] else '=');
      go (i + 3))
  in
  go 0;
  Buffer.contents b

(* Lenient decoder: skips whitespace and stops at padding. *)
let base64_decode s =
  let value c =
    match c with
    | 'A' .. 'Z' -> Some (Char.code c - 65)
    | 'a' .. 'z' -> Some (Char.code c - 71)
    | '0' .. '9' -> Some (Char.code c + 4)
    | '+' | '-' -> Some 62
    | '/' | '_' -> Some 63
    | _ -> None
  in
  let b = Buffer.create (String.length s * 3 / 4) in
  let acc = ref 0 and bits = ref 0 in
  (try
     String.iter
       (fun c ->
         if c = '=' then raise Exit;
         match value c with
         | None -> ()
         | Some v ->
             acc := (!acc lsl 6) lor v;
             bits := !bits + 6;
             if !bits >= 8 then (
               bits := !bits - 8;
               Buffer.add_char b (Char.chr ((!acc lsr !bits) land 0xff))))
       s
   with Exit -> ());
  Buffer.contents b

(* ---------- Processes ---------- *)

let find_in_path exe =
  let sep = if Sys.win32 then ';' else ':' in
  let exts = if Sys.win32 then [ ""; ".exe"; ".cmd"; ".bat" ] else [ "" ] in
  match getenv "PATH" with
  | None -> None
  | Some path ->
      String.split_on_char sep path
      |> List.find_map (fun dir ->
          List.find_map
            (fun ext ->
              let p = Filename.concat dir (exe ^ ext) in
              if Sys.file_exists p && not (Sys.is_directory p) then Some p else None)
            exts)

let rec waitpid_noeintr pid =
  match Unix.waitpid [] pid with
  | _, status -> status
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_noeintr pid

let write_all fd s =
  let len = String.length s in
  let rec go off =
    if off < len then
      match Unix.write_substring fd s off (len - off) with
      | n -> go (off + n)
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> go off
  in
  go 0

(* Read until EOF, or until [limit] bytes have been read. *)
let read_all_fd ?on_chunk ?limit fd =
  let buf = Buffer.create 4096 and chunk = Bytes.create 65536 in
  let full () = match limit with Some l -> Buffer.length buf >= l | None -> false in
  let rec go () =
    if not (full ()) then
      match Unix.read fd chunk 0 (Bytes.length chunk) with
      | 0 -> ()
      | n ->
          Buffer.add_subbytes buf chunk 0 n;
          Option.iter (fun f -> f (Bytes.sub_string chunk 0 n)) on_chunk;
          go ()
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> go ()
  in
  (try go () with Unix.Unix_error _ -> ());
  Buffer.contents buf

type captured = {
  status : Unix.process_status;
  stdout : string;
  stderr : string;
  truncated : bool;  (** stdout hit [max_stdout] and the process was stopped *)
}

(* Run [prog args], writing [input] to its stdin and capturing stdout and
   stderr. stderr is drained on its own thread because Unix.select does not
   work on pipes on Windows. [`Not_found] means the program does not exist. *)
let run_capture ?on_stderr_chunk ?(input = "") ?stdin ?max_stdout prog args =
  match
    let in_r, in_w =
      match stdin with
      (* Inherit e.g. the console; [input] is then ignored. *)
      | Some fd -> (fd, Unix.dup ~cloexec:true fd)
      | None -> Unix.pipe ~cloexec:true ()
    in
    let out_r, out_w = Unix.pipe ~cloexec:true () in
    let err_r, err_w = Unix.pipe ~cloexec:true () in
    (in_r, in_w, out_r, out_w, err_r, err_w)
  with
  | exception Unix.Unix_error (e, _, _) -> Error (`Msg (Unix.error_message e))
  | in_r, in_w, out_r, out_w, err_r, err_w -> (
      match Unix.create_process prog (Array.of_list (prog :: args)) in_r out_w err_w with
      | exception Unix.Unix_error (e, _, _) ->
          List.iter Unix.close [ in_r; in_w; out_r; out_w; err_r; err_w ];
          if e = Unix.ENOENT then Error `Not_found
          else Error (`Msg (Unix.error_message e))
      | pid ->
          List.iter Unix.close
            ((match stdin with Some _ -> [] | None -> [ in_r ]) @ [ out_w; err_w ]);
          let err = ref "" in
          let t =
            Thread.create
              (fun () -> err := read_all_fd ?on_chunk:on_stderr_chunk err_r)
              ()
          in
          (* Feed stdin from a thread too, so a large input cannot deadlock
             against a child that is blocked writing its output. *)
          let w =
            Thread.create
              (fun () ->
                (if stdin = None then
                   try write_all in_w input with Unix.Unix_error _ -> ());
                Unix.close in_w)
              ()
          in
          let out = read_all_fd ?limit:max_stdout out_r in
          let truncated =
            match max_stdout with Some l -> String.length out >= l | None -> false
          in
          (* Enough output: stop the child instead of reading the rest. *)
          (if truncated then try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
          Unix.close out_r;
          Thread.join w;
          Thread.join t;
          Unix.close err_r;
          let status = waitpid_noeintr pid in
          Ok { status; stdout = out; stderr = !err; truncated })

(* Run [prog args] feeding [input] on stdin, discarding output. *)
let run_with_input prog args input =
  match Unix.pipe ~cloexec:true () with
  | exception Unix.Unix_error (e, _, _) -> Error (Unix.error_message e)
  | r, w -> (
      let null =
        Unix.openfile (if Sys.win32 then "NUL" else "/dev/null") [ O_WRONLY ] 0
      in
      match Unix.create_process prog (Array.of_list (prog :: args)) r null null with
      | exception Unix.Unix_error (e, _, _) ->
          List.iter Unix.close [ r; w; null ];
          Error (Printf.sprintf "%s: %s" prog (Unix.error_message e))
      | pid -> (
          Unix.close r;
          Unix.close null;
          (try write_all w input with Unix.Unix_error _ -> ());
          Unix.close w;
          match waitpid_noeintr pid with
          | Unix.WEXITED 0 -> Ok ()
          | Unix.WEXITED n -> Error (Printf.sprintf "%s exited with status %d" prog n)
          | _ -> Error (Printf.sprintf "%s was killed" prog)))

let run_detached prog args =
  let null = Unix.openfile (if Sys.win32 then "NUL" else "/dev/null") [ O_RDWR ] 0 in
  match Unix.create_process prog (Array.of_list (prog :: args)) null null null with
  | exception Unix.Unix_error (e, _, _) ->
      Unix.close null;
      Error (Printf.sprintf "%s: %s" prog (Unix.error_message e))
  | pid ->
      Unix.close null;
      ignore (waitpid_noeintr pid);
      Ok ()

let os =
  lazy
    (if Sys.win32 then `Windows
     else
       match Unix.open_process_args_in "uname" [| "uname"; "-s" |] with
       | exception Unix.Unix_error _ -> `Other
       | ic ->
           let s = try String.trim (input_line ic) with End_of_file -> "" in
           ignore (Unix.close_process_in ic);
           if s = "Darwin" then `Mac else if s = "Linux" then `Linux else `Other)

(* ---------- Clipboard & browser ---------- *)

let osc52 text =
  let payload = base64_encode text in
  let seq = Printf.sprintf "\027]52;c;%s\007" payload in
  match Unix.openfile "/dev/tty" [ O_WRONLY; O_CLOEXEC ] 0 with
  | exception Unix.Unix_error _ -> Error "no terminal available"
  | fd ->
      write_all fd seq;
      Unix.close fd;
      Ok "terminal (OSC 52)"

let copy_to_clipboard text =
  let candidates =
    match Lazy.force os with
    | `Mac -> [ ("pbcopy", []) ]
    | `Windows -> [ ("clip", []) ]
    | `Linux | `Other ->
        (if getenv "WAYLAND_DISPLAY" <> None then [ ("wl-copy", []) ] else [])
        @ [
            ("xclip", [ "-selection"; "clipboard" ]);
            ("xsel", [ "--clipboard"; "--input" ]);
            ("termux-clipboard-set", []);
          ]
  in
  let rec try_ = function
    | [] -> if Sys.win32 then Error "no clipboard tool found" else osc52 text
    | (exe, args) :: rest -> (
        match find_in_path exe with
        | None -> try_ rest
        | Some path -> (
            match run_with_input path args text with
            | Ok () -> Ok exe
            | Error _ -> try_ rest))
  in
  try_ candidates

let read_clipboard () =
  let candidates =
    match Lazy.force os with
    | `Mac -> [ ("pbpaste", []) ]
    | `Windows -> [ ("powershell", [ "-NoProfile"; "-Command"; "Get-Clipboard" ]) ]
    | `Linux | `Other ->
        (if getenv "WAYLAND_DISPLAY" <> None then [ ("wl-paste", [ "--no-newline" ]) ]
         else [])
        @ [
            ("xclip", [ "-selection"; "clipboard"; "-o" ]);
            ("xsel", [ "--clipboard"; "--output" ]);
            ("termux-clipboard-get", []);
          ]
  in
  List.find_map
    (fun (exe, args) ->
      match find_in_path exe with
      | None -> None
      | Some path -> (
          match run_capture path args with
          | Ok { status = Unix.WEXITED 0; stdout; _ } -> Some stdout
          | _ -> None))
    candidates
  |> Option.to_result ~none:"no clipboard tool found"

let open_url url =
  match Lazy.force os with
  | `Mac -> run_detached "open" [ url ]
  | `Windows -> run_detached "rundll32" [ "url.dll,FileProtocolHandler"; url ]
  | `Linux | `Other -> (
      match find_in_path "xdg-open" with
      | Some p -> run_detached p [ url ]
      | None -> Error "xdg-open not found")

(* ---------- Parsing paths typed or dropped into a terminal ---------- *)

let percent_decode s =
  let b = Buffer.create (String.length s) in
  let hex c =
    match c with
    | '0' .. '9' -> Some (Char.code c - 48)
    | 'a' .. 'f' -> Some (Char.code c - 87)
    | 'A' .. 'F' -> Some (Char.code c - 55)
    | _ -> None
  in
  let n = String.length s in
  let rec go i =
    if i < n then
      if s.[i] = '%' && i + 2 < n then (
        match (hex s.[i + 1], hex s.[i + 2]) with
        | Some h, Some l ->
            Buffer.add_char b (Char.chr ((h * 16) + l));
            go (i + 3)
        | _ ->
            Buffer.add_char b s.[i];
            go (i + 1))
      else (
        Buffer.add_char b s.[i];
        go (i + 1))
  in
  go 0;
  Buffer.contents b

let decode_file_url s =
  if starts_with ~prefix:"file://" s then
    let rest = String.sub s 7 (String.length s - 7) in
    let rest =
      if starts_with ~prefix:"localhost/" rest then
        String.sub rest 9 (String.length rest - 9)
      else rest
    in
    percent_decode rest
  else s

(* POSIX-shell-like word splitting: handles 'single', "double" quotes and
   backslash escapes, which is how terminals encode drag-and-dropped paths. *)
let shell_split s =
  let words = ref [] and cur = Buffer.create 64 and in_word = ref false in
  let n = String.length s in
  let flush () =
    if !in_word then words := Buffer.contents cur :: !words;
    Buffer.clear cur;
    in_word := false
  in
  let rec plain i =
    if i < n then
      match s.[i] with
      | ' ' | '\t' | '\n' | '\r' ->
          flush ();
          plain (i + 1)
      | '\\' when i + 1 < n ->
          in_word := true;
          Buffer.add_char cur s.[i + 1];
          plain (i + 2)
      | '\'' ->
          in_word := true;
          single (i + 1)
      | '"' ->
          in_word := true;
          double (i + 1)
      | c ->
          in_word := true;
          Buffer.add_char cur c;
          plain (i + 1)
  and single i =
    if i < n then
      if s.[i] = '\'' then plain (i + 1)
      else (
        Buffer.add_char cur s.[i];
        single (i + 1))
  and double i =
    if i < n then
      match s.[i] with
      | '"' -> plain (i + 1)
      | '\\' when i + 1 < n && String.contains "\"\\$`" s.[i + 1] ->
          Buffer.add_char cur s.[i + 1];
          double (i + 2)
      | c ->
          Buffer.add_char cur c;
          double (i + 1)
  in
  plain 0;
  flush ();
  List.rev !words

(* Interpret user input as one or more local paths. A literal existing path
   wins; otherwise the input is split like a shell would. *)
let parse_paths input =
  let trimmed = String.trim input in
  if trimmed = "" then []
  else
    let literal = expand_tilde trimmed in
    if Sys.file_exists literal then [ literal ]
    else shell_split trimmed |> List.map (fun p -> expand_tilde (decode_file_url p))
