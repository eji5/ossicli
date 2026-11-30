(* Configuration and token resolution.

   The token is looked up in this order:

     1. $DOGGO_TOKEN
     2. $DOGGO_TOKEN_FILE: a file holding the token, e.g. an agenix or
        sops-nix secret at /run/agenix/doggo-token. If it ends in .age it
        is decrypted with age first.
     3. the config file ($OSSICLI_CONFIG, else $XDG_CONFIG_HOME/ossicli/config.json,
        else ~/.config/ossicli/config.json, or %APPDATA%\ossicli\config.json on
        Windows), which may contain one of:
          "token":      the token itself; the file must then be mode 0600
          "token_file": a path, as for DOGGO_TOKEN_FILE
          "age":        { "file": "token.age", "identity": "~/.ssh/id_ed25519" }

   Permissions (POSIX systems):
   - Every file that holds the token, plaintext or age-encrypted, must be owned
     by you and inaccessible to group and others (e.g. mode 0600/0400). ossicli
     refuses to read it otherwise, like ssh does with private keys, and prints
     the chmod command that fixes it. Everything ossicli writes is created with
     mode 0600 inside a 0700 directory.
   - The config file must never be writable by other users: whoever can edit
     it could redirect [api_url] and capture the token. If it holds no token
     itself (only a pointer such as "token_file") it may be world-readable,
     which lets Home Manager manage it as a read-only symlink into the Nix
     store. *)

let ( let* ) = Result.bind
let env_token = "DOGGO_TOKEN"
let env_token_file = "DOGGO_TOKEN_FILE"
let env_config = "OSSICLI_CONFIG"
let env_api_url = "OSSICLI_API_URL"

type age_ref = { file : string; identity : string option }

type t = {
  token : string option;
  token_file : string option;
  age : age_ref option;
  api_url : string option;
}

let empty = { token = None; token_file = None; age = None; api_url = None }

type source =
  | Env_token
  | Env_token_file of string
  | Config_token of string
  | Config_token_file of string
  | Config_age of string

let describe_source = function
  | Env_token -> Printf.sprintf "$%s" env_token
  | Env_token_file p -> Printf.sprintf "$%s (%s)" env_token_file p
  | Config_token p -> Printf.sprintf "config file %s" p
  | Config_token_file p -> Printf.sprintf "token file %s" p
  | Config_age p -> Printf.sprintf "age-encrypted file %s" p

let path () =
  match Util.getenv env_config with
  | Some p -> Util.expand_path p
  | None ->
      let base =
        if Sys.win32 then
          match Util.getenv "APPDATA" with
          | Some d -> d
          | None -> Filename.concat (Util.home ()) "AppData\\Roaming"
        else
          match Util.getenv "XDG_CONFIG_HOME" with
          | Some d -> d
          | None -> Filename.concat (Util.home ()) ".config"
      in
      Filename.concat (Filename.concat base "ossicli") "config.json"

let dir () = Filename.dirname (path ())

(* Relative paths inside the config file are relative to its directory. *)
let resolve_relative p =
  let p = Util.expand_path p in
  if Filename.is_relative p then Filename.concat (dir ()) p else p

(* ---------- Permissions ---------- *)

let owned_by_us (st : Unix.stats) =
  let uid = Unix.getuid () in
  st.st_uid = uid || uid = 0

(* Files holding the token: owner-only, regardless of encryption. *)
let check_owner_only ~what path (st : Unix.stats) =
  if Sys.win32 then Ok ()
  else if not (owned_by_us st) then
    Error
      (Printf.sprintf
         "Refusing to read %s %s: it is owned by another user (uid %d). Only you should \
          own files that hold your token."
         what path st.st_uid)
  else if st.st_perm land 0o077 <> 0 then
    Error
      (Printf.sprintf
         "Refusing to read %s %s: it holds your token but its permissions (%03o) let \
          other users access it. Fix it with:\n\
         \  chmod 600 %s"
         what path st.st_perm (Filename.quote path))
  else Ok ()

(* The config file itself: nobody else may modify it. Root-owned files are
   accepted so Home Manager can link it from the (read-only) Nix store. *)
let check_not_writable_by_others path (st : Unix.stats) =
  if Sys.win32 then Ok ()
  else if not (owned_by_us st || st.st_uid = 0) then
    Error
      (Printf.sprintf
         "Refusing to use config file %s: it is owned by another user (uid %d)." path
         st.st_uid)
  else if st.st_perm land 0o022 <> 0 then
    Error
      (Printf.sprintf
         "Refusing to use config file %s: other users can modify it (mode %03o), which \
          would let them redirect your token. Fix it with:\n\
         \  chmod 600 %s"
         path st.st_perm (Filename.quote path))
  else Ok ()

let check_token_file ~what path =
  match Unix.stat path with
  | exception Unix.Unix_error (e, _, _) ->
      Error (Printf.sprintf "cannot read %s %s: %s" what path (Unix.error_message e))
  | st -> check_owner_only ~what path st

(* ---------- (De)serialisation ---------- *)

let of_json (j : Yojson.Safe.t) =
  let str name = match Api.field name j with Some (`String s) -> Some s | _ -> None in
  let age =
    match Api.field "age" j with
    | Some (`Assoc _ as a) -> (
        match Api.field "file" a with
        | Some (`String file) ->
            let identity =
              match Api.field "identity" a with Some (`String s) -> Some s | _ -> None
            in
            Some { file; identity }
        | _ -> None)
    | _ -> None
  in
  { token = str "token"; token_file = str "token_file"; age; api_url = str "api_url" }

let to_json t : Yojson.Safe.t =
  let opt name = function Some v -> [ (name, `String v) ] | None -> [] in
  `Assoc
    (opt "token" t.token @ opt "token_file" t.token_file
    @ (match t.age with
      | Some a ->
          [ ("age", `Assoc ([ ("file", `String a.file) ] @ opt "identity" a.identity)) ]
      | None -> [])
    @ opt "api_url" t.api_url)

let load () =
  let path = path () in
  match Unix.openfile path [ O_RDONLY; O_CLOEXEC ] 0 with
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Ok empty
  | exception Unix.Unix_error (e, _, _) ->
      Error (Printf.sprintf "cannot read %s: %s" path (Unix.error_message e))
  | fd -> (
      let st = Unix.fstat fd in
      let contents = Util.read_all_fd fd in
      Unix.close fd;
      match Yojson.Safe.from_string contents with
      | exception Yojson.Json_error e ->
          Error (Printf.sprintf "%s is not valid JSON: %s" path e)
      | j ->
          let cfg = of_json j in
          let* () = check_not_writable_by_others path st in
          let* () =
            if cfg.token <> None then check_owner_only ~what:"config file" path st
            else Ok ()
          in
          Ok cfg)

let nix_managed () =
  let p = path () in
  match Unix.lstat p with
  | { st_kind = S_LNK; _ } -> (
      match Unix.readlink p with
      | target -> Util.starts_with ~prefix:"/nix/store/" target
      | exception Unix.Unix_error _ -> false)
  | _ -> false
  | exception Unix.Unix_error _ -> false

(* Create ossicli's config directory (mode 0700) and re-tighten it if needed.
   Only the directory ossicli owns is touched, never e.g. ~/.config itself. *)
let lock_dir () =
  let d = dir () in
  let* () = Util.mkdir_p ~perm:0o700 d in
  if Sys.win32 then Ok ()
  else
    match Unix.stat d with
    | st when st.st_perm land 0o077 <> 0 && owned_by_us st -> (
        match Unix.chmod d 0o700 with
        | () -> Ok ()
        | exception Unix.Unix_error (e, _, _) ->
            Error
              (Printf.sprintf "cannot restrict %s to mode 700: %s" d
                 (Unix.error_message e)))
    | _ -> Ok ()
    | exception Unix.Unix_error (e, _, _) ->
        Error (Printf.sprintf "cannot access %s: %s" d (Unix.error_message e))

(* Write a file holding the token (e.g. token.age) next to the config. *)
let save_secret_file name contents =
  let* () = lock_dir () in
  let p = Filename.concat (dir ()) name in
  let* () = Util.write_file_private p contents in
  Ok p

let save t =
  if nix_managed () then
    Error
      (Printf.sprintf
         "%s is managed by Nix (Home Manager). Configure the token through \
          `programs.ossicli.tokenFile` or `programs.ossicli.age` instead."
         (path ()))
  else
    let p = path () in
    let* () = lock_dir () in
    Util.write_file_private p (Yojson.Safe.pretty_to_string (to_json t) ^ "\n")

let api_url cfg =
  match Util.getenv env_api_url with
  | Some u -> u
  | None -> Option.value cfg.api_url ~default:Api.default_base_url

(* ---------- Tokens ---------- *)

let validate_token raw =
  let tok = String.trim raw in
  if tok = "" then Error "the token is empty"
  else if String.exists (fun c -> Char.code c <= 0x20 || Char.code c = 0x7f) tok then
    Error "the token contains whitespace or control characters"
  else Ok tok

let read_token_file ?identity ~interactive raw_path =
  let p = Util.expand_path raw_path in
  if Util.ends_with ~suffix:".age" p then
    let* () = check_token_file ~what:"encrypted token file" p in
    let identity =
      match identity with Some i -> Some i | None -> Age.default_identity ()
    in
    let* plain = Age.decrypt ?identity ~interactive p in
    validate_token plain
  else
    let* () = check_token_file ~what:"token file" p in
    let* contents = Util.read_file p in
    validate_token contents

let resolve ~interactive () =
  match Util.getenv env_token with
  | Some t ->
      let* tok = validate_token t in
      Ok (tok, Env_token)
  | None -> (
      match Util.getenv env_token_file with
      | Some f ->
          let* tok = read_token_file ~interactive f in
          Ok (tok, Env_token_file (Util.expand_path f))
      | None -> (
          let* cfg = load () in
          match cfg with
          | { token = Some t; _ } ->
              let* tok = validate_token t in
              Ok (tok, Config_token (path ()))
          | { token_file = Some f; _ } ->
              let f = resolve_relative f in
              let* tok = read_token_file ~interactive f in
              Ok (tok, Config_token_file f)
          | { age = Some a; _ } ->
              let file = resolve_relative a.file in
              let identity = Option.map resolve_relative a.identity in
              let* tok = read_token_file ?identity ~interactive file in
              Ok (tok, Config_age file)
          | _ -> Error (Api.error_to_string Api.No_token)))

(* Build an API client, resolving the token. *)
let client ~interactive () =
  let* token, source = resolve ~interactive () in
  let cfg = Result.value (load ()) ~default:empty in
  Ok (Api.create ~base_url:(api_url cfg) ~token (), source)
