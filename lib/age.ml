(* Token encryption with age (https://age-encryption.org).

   ossicli shells out to the `age` CLI, or `rage`, a compatible implementation,
   instead of reimplementing the format. Encrypted tokens are therefore
   ordinary age files: the same format agenix uses. A secret managed by
   agenix (encrypted to your SSH key in secrets.nix) can be decrypted by ossicli
   directly, and `ossicli login --age` writes files agenix can read. *)

let ( let* ) = Result.bind

let program () =
  match Util.getenv "OSSICLI_AGE" with
  | Some p -> Ok p
  | None -> (
      match Util.find_in_path "age" with
      | Some p -> Ok p
      | None -> (
          match Util.find_in_path "rage" with
          | Some p -> Ok p
          | None ->
              Error
                "age is not installed. Install age (https://age-encryption.org) or rage, \
                 or set OSSICLI_AGE to its location."))

let read_prefix ?(max = 65536) path =
  match
    In_channel.with_open_bin path (fun ic ->
        let len = min max (Int64.to_int (In_channel.length ic)) in
        Option.value (In_channel.really_input_string ic len) ~default:"")
  with
  | s -> Ok s
  | exception Sys_error e -> Error e

let contains ~sub s =
  let ls = String.length s and lsub = String.length sub in
  let rec go i = i + lsub <= ls && (String.sub s i lsub = sub || go (i + 1)) in
  go 0

let pem_body ~marker s =
  let begin_ = "-----BEGIN " ^ marker ^ "-----"
  and end_ = "-----END " ^ marker ^ "-----" in
  match String.split_on_char '\n' s with
  | lines ->
      let rec skip = function
        | [] -> []
        | l :: rest -> if String.trim l = begin_ then rest else skip rest
      in
      let rec take acc = function
        | [] -> List.rev acc
        | l :: rest -> if String.trim l = end_ then List.rev acc else take (l :: acc) rest
      in
      String.concat "" (take [] (skip lines))

(* The binary header of an age file, de-armoring if necessary. *)
let age_header s =
  if Util.starts_with ~prefix:"-----BEGIN AGE ENCRYPTED FILE-----" s then
    Util.base64_decode (pem_body ~marker:"AGE ENCRYPTED FILE" s)
  else s

let is_age_file s =
  Util.starts_with ~prefix:"age-encryption.org/" s
  || Util.starts_with ~prefix:"-----BEGIN AGE ENCRYPTED FILE-----" s

(* Would decrypting this file need a passphrase typed at the terminal? *)
let file_needs_passphrase path =
  match read_prefix ~max:8192 path with
  | Error _ -> false
  | Ok s -> contains ~sub:"\n-> scrypt " (age_header s)

(* Is this identity file protected by a passphrase? *)
let identity_needs_passphrase path =
  match read_prefix path with
  | Error _ -> false
  | Ok s ->
      if is_age_file s then true
      else if contains ~sub:"-----BEGIN OPENSSH PRIVATE KEY-----" s then
        (* openssh-key-v1\0, then a length-prefixed cipher name *)
        let raw = Util.base64_decode (pem_body ~marker:"OPENSSH PRIVATE KEY" s) in
        let magic = "openssh-key-v1\000" in
        let m = String.length magic in
        if String.length raw < m + 4 || String.sub raw 0 m <> magic then false
        else
          let len = Int32.to_int (String.get_int32_be raw m) in
          len > 0
          && String.length raw >= m + 4 + len
          && String.sub raw (m + 4) len <> "none"
      else contains ~sub:"ENCRYPTED" s

let default_identities () =
  let h = Util.home () in
  let ( / ) = Filename.concat in
  [
    h / ".ssh" / "id_ed25519";
    h / ".ssh" / "id_rsa";
    h / ".config" / "age" / "keys.txt";
    h / ".config" / "sops" / "age" / "keys.txt";
  ]

(* The identity to use when none was configured explicitly. *)
let default_identity () =
  match Util.getenv "OSSICLI_AGE_IDENTITY" with
  | Some p -> Some (Util.expand_path p)
  | None -> List.find_opt Sys.file_exists (default_identities ())

let stderr_message prog stderr =
  let lines =
    String.split_on_char '\n' stderr |> List.map String.trim |> List.filter (( <> ) "")
  in
  let lines = List.filter (fun l -> not (Util.starts_with ~prefix:"[" l)) lines in
  match lines with
  | [] -> Printf.sprintf "%s failed" (Filename.basename prog)
  | l :: _ -> l

let decrypt ?identity ~interactive path =
  let path = Util.expand_path path in
  let identity = Option.map Util.expand_path identity in
  let* () =
    if Sys.file_exists path then Ok () else Error (Printf.sprintf "%s: no such file" path)
  in
  let* () =
    if interactive then Ok ()
    else if file_needs_passphrase path then
      Error
        (Printf.sprintf
           "%s is passphrase-encrypted, which needs an interactive terminal. In \
            non-interactive contexts (such as the MCP server), use an age/SSH identity \
            without a passphrase, a decrypted agenix secret (DOGGO_TOKEN_FILE), or \
            DOGGO_TOKEN."
           path)
    else
      match identity with
      | Some id when identity_needs_passphrase id ->
          Error
            (Printf.sprintf
               "The identity %s is passphrase-protected, which needs an interactive \
                terminal. In non-interactive contexts (such as the MCP server), point \
                DOGGO_TOKEN_FILE at the decrypted agenix secret instead."
               id)
      | _ -> Ok ()
  in
  let* prog = program () in
  let args =
    [ "--decrypt" ]
    @ (match identity with Some id -> [ "--identity"; id ] | None -> [])
    @ [ path ]
  in
  match Util.run_capture prog args with
  | Error `Not_found -> Error (Printf.sprintf "%s: not found" prog)
  | Error (`Msg e) -> Error e
  | Ok { status = Unix.WEXITED 0; stdout; _ } -> Ok stdout
  | Ok { stderr; _ } -> Error ("age: " ^ stderr_message prog stderr)

(* What to encrypt to. *)
type target =
  | Recipients of string list  (** age1…, ssh-ed25519 …, or paths to recipient files *)
  | Passphrase  (** age prompts for it on the terminal *)

let recipient_args rs =
  List.concat_map
    (fun r ->
      let p = Util.expand_path r in
      if Sys.file_exists p then [ "--recipients-file"; p ] else [ "--recipient"; r ])
    rs

(* Recipient(s) matching an identity: its ".pub" file for SSH keys, or the
   "# public key:" comments age-keygen writes into key files. *)
let recipients_for_identity identity =
  let identity = Util.expand_path identity in
  let pub = identity ^ ".pub" in
  if Sys.file_exists pub then Ok [ pub ]
  else
    match Util.read_file identity with
    | Error e -> Error e
    | Ok s -> (
        let keys =
          String.split_on_char '\n' s
          |> List.filter_map (fun l ->
              let l = String.trim l in
              let prefix = "# public key:" in
              if Util.starts_with ~prefix l then
                Some
                  (String.trim
                     (String.sub l (String.length prefix)
                        (String.length l - String.length prefix)))
              else None)
        in
        match keys with
        | [] ->
            Error
              (Printf.sprintf
                 "cannot find the public key for %s (expected %s); pass --age-recipient \
                  explicitly"
                 identity pub)
        | ks -> Ok ks)

let encrypt target plaintext =
  let* prog = program () in
  let args =
    [ "--encrypt"; "--armor" ]
    @
    match target with
    | Passphrase -> [ "--passphrase" ]
    | Recipients rs -> recipient_args rs
  in
  match Util.run_capture ~input:plaintext prog args with
  | Error `Not_found -> Error (Printf.sprintf "%s: not found" prog)
  | Error (`Msg e) -> Error e
  | Ok { status = Unix.WEXITED 0; stdout; _ } -> Ok stdout
  | Ok { stderr; _ } -> Error ("age: " ^ stderr_message prog stderr)
