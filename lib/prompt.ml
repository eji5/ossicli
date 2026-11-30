(* Interactive terminal input that works even when stdin/stdout are
   redirected, by talking to the controlling terminal directly. *)

let interactive () = Util.is_tty Unix.stdin && Util.is_tty Unix.stderr

let read_line_fd fd =
  let b = Buffer.create 64 and c = Bytes.create 1 in
  let rec go () =
    match Unix.read fd c 0 1 with
    | 0 -> if Buffer.length b = 0 then None else Some (Buffer.contents b)
    | _ -> (
        match Bytes.get c 0 with
        | '\n' -> Some (Buffer.contents b)
        | '\r' -> go ()
        | ch ->
            Buffer.add_char b ch;
            go ())
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> go ()
  in
  go ()

let with_tty f =
  match Unix.openfile "/dev/tty" [ O_RDWR; O_CLOEXEC ] 0 with
  | exception Unix.Unix_error _ -> None
  | fd -> Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> f fd)

(* Windows has no /dev/tty or termios; PowerShell can read a hidden line. *)
let windows_read_secret prompt =
  let script =
    Printf.sprintf
      "$s = Read-Host -AsSecureString -Prompt '%s'; \
       [Runtime.InteropServices.Marshal]::PtrToStringBSTR([Runtime.InteropServices.Marshal]::SecureStringToBSTR($s))"
      (String.concat "''" (String.split_on_char '\'' prompt))
  in
  match
    (* PowerShell must see the real console to read a hidden line. *)
    Util.run_capture ~stdin:Unix.stdin "powershell" [ "-NoProfile"; "-Command"; script ]
  with
  | Ok { status = Unix.WEXITED 0; stdout; _ } -> Some (String.trim stdout)
  | _ -> None

let read_secret prompt =
  if Sys.win32 then windows_read_secret prompt
  else
    with_tty (fun fd ->
        Util.write_all fd prompt;
        match Unix.tcgetattr fd with
        | exception Unix.Unix_error _ -> read_line_fd fd
        | attr ->
            let restore () =
              (try Unix.tcsetattr fd Unix.TCSANOW attr with Unix.Unix_error _ -> ());
              Util.write_all fd "\n"
            in
            let previous =
              Sys.signal Sys.sigint
                (Sys.Signal_handle
                   (fun _ ->
                     restore ();
                     exit 130))
            in
            Unix.tcsetattr fd Unix.TCSAFLUSH { attr with c_echo = false };
            Fun.protect
              ~finally:(fun () ->
                restore ();
                Sys.set_signal Sys.sigint previous)
              (fun () -> read_line_fd fd))

let read_line prompt =
  if Sys.win32 || Util.is_tty Unix.stdin then (
    prerr_string prompt;
    flush stderr;
    In_channel.input_line stdin)
  else
    with_tty (fun fd ->
        Util.write_all fd prompt;
        read_line_fd fd)

let confirm ?(default = false) question =
  let hint = if default then "[Y/n]" else "[y/N]" in
  match read_line (Printf.sprintf "%s %s " question hint) with
  | None -> false
  | Some s -> (
      match String.lowercase_ascii (String.trim s) with
      | "" -> default
      | "y" | "yes" -> true
      | _ -> false)
