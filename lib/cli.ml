(* Command-line interface. *)

open Cmdliner

let ( let* ) = Result.bind

(* ---------- Output helpers ---------- *)

let color = lazy (Util.is_tty Unix.stderr && Util.getenv "NO_COLOR" = None)
let out_color = lazy (Util.is_tty Unix.stdout && Util.getenv "NO_COLOR" = None)

let paint ?(out = false) code s =
  if Lazy.force (if out then out_color else color) then
    Printf.sprintf "\027[%sm%s\027[0m" code s
  else s

let info fmt = Printf.ksprintf (fun s -> prerr_endline s) fmt
let ok fmt = Printf.ksprintf (fun s -> prerr_endline (paint "32" "✓ " ^ s)) fmt
let print_json j = print_endline (Yojson.Safe.pretty_to_string j)
let exit_ok = 0
let exit_failure = 1
let exit_auth = 3

let report_error msg =
  prerr_endline (paint "1;31" "error:" ^ " " ^ msg);
  exit_failure

let api_error e =
  prerr_endline (paint "1;31" "error:" ^ " " ^ Api.error_to_string e);
  match e with Api.No_token | Api.Unauthorized _ -> exit_auth | _ -> exit_failure

(* Resolve the token and build a client, or explain how to log in. *)
let with_api f =
  match Config.client ~interactive:(Prompt.interactive ()) () with
  | Error msg ->
      prerr_endline (paint "1;31" "error:" ^ " " ^ msg);
      exit_auth
  | Ok (api, _source) -> f api

let progress_printer label =
  if not (Util.is_tty Unix.stderr) then None
  else
    Some
      (fun pct ->
        let w = 24 in
        let filled = int_of_float (float_of_int w *. pct /. 100.) in
        let bar =
          String.concat "" (List.init w (fun i -> if i < filled then "█" else "░"))
        in
        Printf.eprintf "\r\027[K%s %s %3.0f%%%!" label bar pct)

let clear_progress () = if Util.is_tty Unix.stderr then prerr_string "\r\027[K"

(* ---------- Common arguments ---------- *)

let json_arg =
  Arg.(value & flag & info [ "json" ] ~doc:"Print machine-readable JSON on stdout.")

let short_name_doc = "The file's short name (e.g. $(b,UADWzr.png)) or its full URL."

(* ---------- upload ---------- *)

let upload_cmd =
  let files =
    Arg.(
      non_empty & pos_all string []
      & info [] ~docv:"FILE" ~doc:"Files to upload. Use $(b,-) to read from stdin.")
  in
  let name =
    Arg.(
      value
      & opt (some string) None
      & info [ "n"; "name" ] ~docv:"NAME"
          ~doc:
            "File name to record on doggo.ninja (defaults to the local file name; \
             required for stdin uploads to pick a sensible type).")
  in
  let mime =
    Arg.(
      value
      & opt (some string) None
      & info [ "t"; "type" ] ~docv:"MIME"
          ~doc:"MIME type (guessed from the extension otherwise).")
  in
  let copy =
    Arg.(
      value & flag
      & info [ "c"; "copy" ] ~doc:"Copy the resulting URL(s) to the clipboard.")
  in
  let run files name mime copy json =
    with_api (fun api ->
        if name <> None && List.length files > 1 then
          report_error "--name can only be used with a single file"
        else
          let upload_one path =
            if path = "-" then (
              let contents =
                In_channel.input_all
                  (set_binary_mode_in stdin true;
                   stdin)
              in
              let name = Option.value name ~default:"stdin" in
              let progress = progress_printer ("Uploading " ^ name) in
              let r = Api.upload_string ?progress ?mime_type:mime api ~name contents in
              clear_progress ();
              r)
            else
              let path = Util.expand_tilde path in
              let label = "Uploading " ^ Util.basename path in
              let progress = progress_printer label in
              let r = Api.upload ?progress ?mime_type:mime ?original_name:name api path in
              clear_progress ();
              r
          in
          let results = List.map (fun p -> (p, upload_one p)) files in
          let uploaded = List.filter_map (fun (_, r) -> Result.to_option r) results in
          let failures =
            List.filter_map
              (fun (p, r) -> match r with Error e -> Some (p, e) | Ok _ -> None)
              results
          in
          List.iter
            (fun (p, e) ->
              prerr_endline
                (paint "1;31" "error:" ^ " " ^ p ^ ": " ^ Api.error_to_string e))
            failures;
          if json then
            print_json
              (match uploaded with
              | [ f ] when List.length files = 1 -> Api.file_to_json f
              | fs -> `List (List.map Api.file_to_json fs))
          else List.iter (fun (f : Api.file) -> print_endline f.url) uploaded;
          (if copy && uploaded <> [] then
             let urls =
               String.concat "\n" (List.map (fun (f : Api.file) -> f.url) uploaded)
             in
             match Util.copy_to_clipboard urls with
             | Ok _ -> if not json then ok "Copied to clipboard"
             | Error e -> info "Could not copy to clipboard: %s" e);
          if failures = [] then exit_ok
          else
            match failures with
            | (_, e) :: _ when List.length failures = List.length files -> (
                match e with
                | Api.No_token | Api.Unauthorized _ -> exit_auth
                | _ -> exit_failure)
            | _ -> exit_failure)
  in
  Cmd.v
    (Cmd.info "upload" ~doc:"Upload files and print their URLs."
       ~man:
         [
           `S Manpage.s_examples;
           `Pre "  ossicli upload screenshot.png";
           `Pre "  ossicli upload -c *.png              # copy URLs to the clipboard";
           `Pre "  git diff | ossicli upload - -n fix.diff";
         ])
    Term.(const run $ files $ name $ mime $ copy $ json_arg)

(* ---------- list ---------- *)

let print_table (files : Api.file list) =
  let rows =
    List.map
      (fun (f : Api.file) ->
        [
          f.short_name;
          Util.human_size f.size;
          string_of_int f.hits;
          Util.local_date_of_ms f.updated_at;
          Util.sanitize f.original_name;
        ])
      files
  in
  let header = [ "SHORT NAME"; "SIZE"; "HITS"; "UPDATED"; "NAME" ] in
  let widths =
    List.fold_left
      (fun ws row -> List.map2 (fun w c -> max w (String.length c)) ws row)
      (List.map String.length header)
      rows
  in
  let right = [ false; true; true; false; false ] in
  let line ?(head = false) cells =
    let cells =
      List.mapi
        (fun i c ->
          let w = List.nth widths i and r = List.nth right i in
          let pad = String.make (max 0 (w - String.length c)) ' ' in
          if i = List.length cells - 1 then c else if r then pad ^ c else c ^ pad)
        cells
    in
    let s = String.concat "  " cells in
    print_endline (if head then paint ~out:true "2" s else s)
  in
  line ~head:true header;
  List.iter line rows

let list_cmd =
  let count =
    Arg.(
      value & opt int 50
      & info [ "n"; "count" ] ~docv:"N" ~doc:"Show the $(docv) most recent files.")
  in
  let all =
    Arg.(value & flag & info [ "a"; "all" ] ~doc:"Show all files (can be slow).")
  in
  let search =
    Arg.(
      value
      & opt (some string) None
      & info [ "s"; "search" ] ~docv:"TEXT"
          ~doc:
            "Only show files whose name contains $(docv) (case-insensitive; scans all \
             files).")
  in
  let quiet =
    Arg.(
      value & flag & info [ "q"; "quiet" ] ~doc:"Only print short names, one per line.")
  in
  let urls = Arg.(value & flag & info [ "urls" ] ~doc:"Only print URLs, one per line.") in
  let run count all search quiet urls json =
    with_api (fun api ->
        let fetch_count = if all || search <> None then None else Some count in
        match Api.list_files ?count:fetch_count api with
        | Error e -> api_error e
        | Ok files ->
            let files =
              match search with
              | Some q -> List.filter (Api.matches q) files
              | None -> files
            in
            let files =
              if (not all) && search <> None then
                List.filteri (fun i _ -> i < count) files
              else files
            in
            if json then print_json (`List (List.map Api.file_to_json files))
            else if quiet then
              List.iter (fun (f : Api.file) -> print_endline f.short_name) files
            else if urls then List.iter (fun (f : Api.file) -> print_endline f.url) files
            else if files = [] then info "No files."
            else print_table files;
            exit_ok)
  in
  Cmd.v
    (Cmd.info "list" ~doc:"List uploaded files, newest first.")
    Term.(const run $ count $ all $ search $ quiet $ urls $ json_arg)

(* ---------- info ---------- *)

let short_name_pos ?(doc = short_name_doc) () =
  Arg.(required & pos 0 (some string) None & info [] ~docv:"FILE" ~doc)

let print_file (f : Api.file) =
  let row k v =
    Printf.printf "%s  %s\n" (paint ~out:true "2" (Printf.sprintf "%-10s" k)) v
  in
  row "Name" (Util.sanitize f.original_name);
  row "Short name" f.short_name;
  row "URL" f.url;
  row "Type" f.mime_type;
  row "Size" (Printf.sprintf "%s (%d bytes)" (Util.human_size f.size) f.size);
  row "Hits" (string_of_int f.hits);
  row "Updated" (Util.local_date_of_ms f.updated_at)

let info_cmd =
  let run sn json =
    with_api (fun api ->
        match Api.get_file api sn with
        | Error e -> api_error e
        | Ok f ->
            if json then print_json (Api.file_to_json f) else print_file f;
            exit_ok)
  in
  Cmd.v
    (Cmd.info "info" ~doc:"Show details about a file.")
    Term.(const run $ short_name_pos () $ json_arg)

(* ---------- delete ---------- *)

let delete_cmd =
  let names =
    Arg.(non_empty & pos_all string [] & info [] ~docv:"FILE" ~doc:short_name_doc)
  in
  let yes =
    Arg.(value & flag & info [ "y"; "yes" ] ~doc:"Do not ask for confirmation.")
  in
  let run names yes json =
    with_api (fun api ->
        let names = List.map Api.normalize_short_name names in
        let confirmed =
          yes
          ||
          if Prompt.interactive () then
            Prompt.confirm
              (Printf.sprintf "Permanently delete %s?" (String.concat ", " names))
          else (
            prerr_endline
              (paint "1;31" "error:"
             ^ " refusing to delete without confirmation; pass --yes in non-interactive \
                use");
            false)
        in
        if not confirmed then exit_failure
        else
          let results = List.map (fun n -> (n, Api.delete api n)) names in
          let failed = ref false in
          List.iter
            (fun (n, r) ->
              match r with
              | Ok () -> if not json then ok "Deleted %s" n
              | Error e ->
                  failed := true;
                  prerr_endline
                    (paint "1;31" "error:" ^ " " ^ n ^ ": " ^ Api.error_to_string e))
            results;
          if json then
            print_json
              (`Assoc
                 [
                   ( "deleted",
                     `List
                       (List.filter_map
                          (fun (n, r) ->
                            if Result.is_ok r then Some (`String n) else None)
                          results) );
                 ]);
          if !failed then exit_failure else exit_ok)
  in
  Cmd.v
    (Cmd.info "delete" ~doc:"Permanently delete files.")
    Term.(const run $ names $ yes $ json_arg)

(* ---------- replace ---------- *)

let replace_cmd =
  let file =
    Arg.(
      required & pos 1 (some string) None & info [] ~docv:"PATH" ~doc:"The new contents.")
  in
  let mime =
    Arg.(
      value & opt (some string) None & info [ "t"; "type" ] ~docv:"MIME" ~doc:"MIME type.")
  in
  let run sn path mime json =
    with_api (fun api ->
        let path = Util.expand_tilde path in
        let progress = progress_printer ("Replacing " ^ Api.normalize_short_name sn) in
        let r = Api.replace ?progress ?mime_type:mime api sn path in
        clear_progress ();
        match r with
        | Error e -> api_error e
        | Ok f ->
            if json then print_json (Api.file_to_json f) else print_endline f.url;
            exit_ok)
  in
  Cmd.v
    (Cmd.info "replace" ~doc:"Replace a file's contents while keeping its URL.")
    Term.(const run $ short_name_pos () $ file $ mime $ json_arg)

(* ---------- download ---------- *)

let safe_local_name (f : Api.file) =
  let n = Util.basename (Util.sanitize f.original_name) in
  if n = "" || n = "." || n = ".." then f.short_name else n

let download_cmd =
  let output =
    Arg.(
      value
      & opt (some string) None
      & info [ "o"; "output" ] ~docv:"PATH"
          ~doc:
            "Where to save the file ($(b,-) for stdout). Defaults to its original name.")
  in
  let force =
    Arg.(value & flag & info [ "f"; "force" ] ~doc:"Overwrite existing files.")
  in
  let run sn output force json =
    with_api (fun api ->
        match Api.get_file api sn with
        | Error e -> api_error e
        | Ok f -> (
            let to_stdout = output = Some "-" in
            let dest =
              match output with
              | Some "-" -> Filename.temp_file "ossicli-" ".download"
              | Some p ->
                  let p = Util.expand_tilde p in
                  if Sys.file_exists p && Sys.is_directory p then
                    Filename.concat p (safe_local_name f)
                  else p
              | None -> safe_local_name f
            in
            if (not to_stdout) && Sys.file_exists dest && not force then
              report_error (dest ^ " already exists (use --force to overwrite)")
            else
              let progress =
                if to_stdout then None
                else progress_printer ("Downloading " ^ f.short_name)
              in
              let r = Api.download ?progress api f ~dest in
              clear_progress ();
              match r with
              | Error e -> api_error e
              | Ok () ->
                  if to_stdout then (
                    (match Util.read_file dest with
                    | Ok s ->
                        set_binary_mode_out stdout true;
                        print_string s
                    | Error _ -> ());
                    try Sys.remove dest with Sys_error _ -> ())
                  else if json then
                    print_json
                      (`Assoc [ ("path", `String dest); ("file", Api.file_to_json f) ])
                  else ok "Saved %s" dest;
                  exit_ok))
  in
  Cmd.v
    (Cmd.info "download" ~doc:"Download a file.")
    Term.(const run $ short_name_pos () $ output $ force $ json_arg)

(* ---------- open / copy ---------- *)

let open_cmd =
  let run sn =
    with_api (fun api ->
        match Api.get_file api sn with
        | Error e -> api_error e
        | Ok f -> (
            match Util.open_url f.url with
            | Ok () -> exit_ok
            | Error e -> report_error ("could not open a browser: " ^ e)))
  in
  Cmd.v
    (Cmd.info "open" ~doc:"Open a file in the web browser.")
    Term.(const run $ short_name_pos ())

(* ---------- web login ---------- *)

let console_shortcuts () =
  match Lazy.force Util.os with
  | `Mac -> "⌥⌘J in Chrome/Edge/Brave/Arc, ⌥⌘C in Safari, ⌥⌘K in Firefox"
  | _ -> "Ctrl+Shift+J in Chrome/Edge/Brave, Ctrl+Shift+K in Firefox"

let web_domain_arg ~doc =
  Arg.(
    value
    & opt (some (enum (List.map (fun d -> (d, d)) Api.known_domains))) None
    & info [ "d"; "domain" ] ~docv:"DOMAIN" ~doc)

(* The website keeps its session in localStorage["token"], which only a
   script running on that site can read or set. *)
let web_export_script = {|copy(localStorage.getItem("token"))|}

let web_login_script token =
  Printf.sprintf "localStorage.setItem(\"token\", %s); location.reload();"
    (Yojson.Safe.to_string (`String token))

let web_cmd =
  let domain =
    web_domain_arg
      ~doc:
        "Site to log into: $(b,doggo.ninja) or $(b,ninja.dog). Defaults to your \
         preferred domain."
  in
  let print =
    Arg.(
      value & flag
      & info [ "print" ]
          ~doc:
            "Print the script on stdout instead of copying it (it contains your token).")
  in
  let no_open = Arg.(value & flag & info [ "no-open" ] ~doc:"Don't open the browser.") in
  let run domain print no_open =
    with_api (fun api ->
        let domain =
          match domain with
          | Some d -> Ok d
          | None -> Result.map (fun (u : Api.user) -> u.preferred_domain) (Api.me api)
        in
        match (domain, api.token) with
        | Error e, _ -> api_error e
        | _, None -> api_error Api.No_token
        | Ok domain, Some token -> (
            let domain = if domain = "" then "doggo.ninja" else domain in
            let url = "https://" ^ domain ^ "/" in
            let script = web_login_script token in
            let delivered =
              if print then (
                print_endline script;
                Ok ())
              else
                match Util.copy_to_clipboard script with
                | Ok _ ->
                    ok "Copied a login script for %s to the clipboard" domain;
                    Ok ()
                | Error e ->
                    Error
                      (Printf.sprintf
                         "could not copy to the clipboard (%s); run again with --print \
                          to print the script instead"
                         e)
            in
            match delivered with
            | Error e -> report_error e
            | Ok () ->
                (if not no_open then
                   match Util.open_url url with
                   | Ok () -> info "  Opened %s" url
                   | Error e -> info "  Could not open a browser (%s); go to %s" e url);
                let console = console_shortcuts () in
                info
                  "  Paste it into the browser's developer console (%s) and press Enter."
                  console;
                info "  Chrome may first ask you to type \"allow pasting\".";
                if not print then
                  info
                    "  Your clipboard now holds your token; copy something else \
                     afterwards.";
                exit_ok))
  in
  Cmd.v
    (Cmd.info "web" ~doc:"Log into the doggo.ninja website with your token."
       ~man:
         [
           `S Manpage.s_description;
           `P
             "The website stores its login in the browser's local storage, which nothing \
              outside the site can write. This copies a one-line script that sets it, \
              opens the site, and tells you where to paste it.";
           `S Manpage.s_examples;
           `Pre "  ossicli web";
           `Pre "  ossicli web --domain ninja.dog";
         ])
    Term.(const run $ domain $ print $ no_open)

(* ---------- account ---------- *)

let whoami_cmd =
  let run json =
    match Config.client ~interactive:(Prompt.interactive ()) () with
    | Error msg ->
        ignore (report_error msg);
        exit_auth
    | Ok (api, source) -> (
        match Api.me api with
        | Error e -> api_error e
        | Ok u ->
            if json then
              print_json
                (match Api.user_to_json u with
                | `Assoc l ->
                    `Assoc
                      (l @ [ ("tokenSource", `String (Config.describe_source source)) ])
                | j -> j)
            else (
              Printf.printf "%s\n" (paint ~out:true "1" u.name);
              Printf.printf "  storage used    %s\n" (Util.human_size u.usage);
              Printf.printf "  domain          %s\n" u.preferred_domain;
              if u.admin then Printf.printf "  admin           yes\n";
              Printf.printf "  token from      %s\n" (Config.describe_source source));
            exit_ok)
  in
  Cmd.v
    (Cmd.info "whoami" ~doc:"Show the logged-in account and where the token comes from.")
    Term.(const run $ json_arg)

let domain_cmd =
  let domain =
    Arg.(
      value
      & pos 0 (some (enum (List.map (fun d -> (d, d)) Api.known_domains))) None
      & info [] ~docv:"DOMAIN"
          ~doc:
            "Set the preferred domain for new URLs: $(b,doggo.ninja) or $(b,ninja.dog).")
  in
  let run domain json =
    with_api (fun api ->
        match domain with
        | None -> (
            match Api.me api with
            | Error e -> api_error e
            | Ok u ->
                if json then
                  print_json (`Assoc [ ("preferredDomain", `String u.preferred_domain) ])
                else print_endline u.preferred_domain;
                exit_ok)
        | Some d -> (
            match Api.set_domain api d with
            | Error e -> api_error e
            | Ok () ->
                if json then print_json (`Assoc [ ("preferredDomain", `String d) ])
                else ok "New URLs will use %s" d;
                exit_ok))
  in
  Cmd.v
    (Cmd.info "domain" ~doc:"Show or set the preferred domain for new URLs.")
    Term.(const run $ domain $ json_arg)

(* ---------- login / logout ---------- *)

type storage =
  | Plain
  | Age_identity of string option
  | Age_recipients of string list
  | Age_passphrase

let read_token ~with_token =
  if with_token || not (Prompt.interactive ()) then
    match In_channel.input_line stdin with
    | Some l -> Ok l
    | None -> Error "no token on stdin"
  else
    match Prompt.read_secret "Paste your doggo.ninja token (input is hidden): " with
    | Some t -> Ok t
    | None -> Error "could not read the token from the terminal"

(* Copy a script that copies the website's token, open the site, then read
   the token back from the clipboard once the user has run it. *)
let read_token_from_web ~domain =
  let domain = Option.value domain ~default:"doggo.ninja" in
  let url = "https://" ^ domain ^ "/" in
  if not (Prompt.interactive ()) then Error "--from-web needs an interactive terminal"
  else (
    (match Util.copy_to_clipboard web_export_script with
    | Ok _ -> ok "Copied an export script to the clipboard"
    | Error _ -> info "Copy this script: %s" web_export_script);
    (match Util.open_url url with
    | Ok () -> info "  Opened %s (log in there first if you aren't)" url
    | Error _ -> info "  Go to %s and log in" url);
    info "  Paste the script into the developer console (%s) and press Enter."
      (console_shortcuts ());
    info
      "  It copies your token to the clipboard. Chrome may first ask you to type \"allow \
       pasting\".";
    match Prompt.read_line "  Then press Enter here... " with
    | None -> Error "cancelled"
    | Some _ -> (
        let from_clipboard =
          match Util.read_clipboard () with
          | Ok s -> Some (String.trim s)
          | Error _ -> None
        in
        let finish tok =
          (* The clipboard now holds the token; don't leave it there. *)
          ignore (Util.copy_to_clipboard "");
          Ok tok
        in
        match from_clipboard with
        | Some "null" ->
            Error (Printf.sprintf "you don't seem to be logged in on %s" domain)
        | Some s
          when s <> "" && s <> web_export_script && Result.is_ok (Config.validate_token s)
          ->
            finish s
        | _ -> (
            match
              Prompt.read_secret
                "  Couldn't find a token on the clipboard. Paste it here (input is \
                 hidden): "
            with
            | Some t -> finish t
            | None -> Error "could not read the token")))

let store_token storage token =
  let* cfg = Config.load () in
  let cfg = { cfg with Config.token = None; token_file = None; age = None } in
  match storage with
  | Plain ->
      let* () = Config.save { cfg with token = Some token } in
      Ok "plaintext (mode 600)"
  | Age_identity _ | Age_recipients _ | Age_passphrase ->
      let* target, identity =
        match storage with
        | Age_passphrase -> Ok (Age.Passphrase, None)
        | Age_recipients rs -> Ok (Age.Recipients rs, None)
        | Age_identity id -> (
            let id =
              match id with
              | Some i -> Some (Util.expand_path i)
              | None -> Age.default_identity ()
            in
            match id with
            | None ->
                Error
                  "no age or SSH identity found (looked for ~/.ssh/id_ed25519, \
                   ~/.ssh/id_rsa, ~/.config/age/keys.txt). Pass --age-identity PATH, \
                   --age-recipient KEY or --age-passphrase."
            | Some id ->
                let* rs = Age.recipients_for_identity id in
                Ok (Age.Recipients rs, Some id))
        | Plain -> assert false
      in
      let* ciphertext = Age.encrypt target (token ^ "\n") in
      let* file = Config.save_secret_file "token.age" ciphertext in
      let* () = Config.save { cfg with age = Some { file; identity } } in
      Ok
        (match identity with
        | Some id -> Printf.sprintf "age-encrypted to %s (mode 600)" id
        | None -> "age-encrypted (mode 600)")

let login_cmd =
  let with_token =
    Arg.(
      value & flag
      & info [ "with-token" ] ~doc:"Read the token from stdin instead of prompting.")
  in
  let age =
    Arg.(
      value & flag
      & info [ "age" ]
          ~doc:
            "Encrypt the stored token with age, to your SSH or age identity. Without \
             --age-identity, the first of ~/.ssh/id_ed25519, ~/.ssh/id_rsa and \
             ~/.config/age/keys.txt is used; the file is compatible with agenix.")
  in
  let identity =
    Arg.(
      value
      & opt (some string) None
      & info [ "age-identity" ] ~docv:"PATH"
          ~doc:"Identity (private key) used to decrypt the token; implies --age.")
  in
  let recipients =
    Arg.(
      value & opt_all string []
      & info [ "age-recipient" ] ~docv:"KEY"
          ~doc:
            "Encrypt to this age/SSH public key or recipients file (repeatable); implies \
             --age. Decryption then needs a matching identity via \
             $(b,OSSICLI_AGE_IDENTITY).")
  in
  let passphrase =
    Arg.(
      value & flag
      & info [ "age-passphrase" ]
          ~doc:"Encrypt with a passphrase (age prompts for it; needed on every use).")
  in
  let no_verify =
    Arg.(
      value & flag & info [ "no-verify" ] ~doc:"Do not check the token against the API.")
  in
  let from_web =
    Arg.(
      value & flag
      & info [ "w"; "from-web" ]
          ~doc:
            "Take the token from the website you are already logged into: copies a \
             script to paste into the site's developer console, then reads the token \
             back from the clipboard.")
  in
  let domain = web_domain_arg ~doc:"Website to take the token from with --from-web." in
  let run with_token age identity recipients passphrase no_verify from_web domain =
    let storage =
      if passphrase then Age_passphrase
      else if recipients <> [] then Age_recipients recipients
      else if age || identity <> None then Age_identity identity
      else Plain
    in
    let result =
      let* raw =
        if from_web then read_token_from_web ~domain else read_token ~with_token
      in
      let* token = Config.validate_token raw in
      let* user =
        if no_verify then Ok None
        else
          let cfg = Result.value (Config.load ()) ~default:Config.empty in
          let api = Api.create ~base_url:(Config.api_url cfg) ~token () in
          Result.map Option.some (Result.map_error Api.error_to_string (Api.me api))
      in
      let* how = store_token storage token in
      Ok (user, how)
    in
    match result with
    | Error e -> report_error e
    | Ok (user, how) ->
        (match user with
        | Some u -> ok "Logged in as %s" u.name
        | None -> ok "Token saved");
        info "  stored in %s, %s" (Config.path ()) how;
        if Util.getenv Config.env_token <> None then
          info "  note: $%s is set and takes precedence over the saved token"
            Config.env_token;
        exit_ok
  in
  Cmd.v
    (Cmd.info "login" ~doc:"Save your doggo.ninja token."
       ~man:
         [
           `S Manpage.s_description;
           `P
             "Stores the token in ossicli's config file, readable only by you (mode \
              600). With $(b,--age) the token is encrypted with age first. \
              Alternatively, skip this command entirely and set $(b,DOGGO_TOKEN), or \
              $(b,DOGGO_TOKEN_FILE) (e.g. an agenix secret path).";
           `S Manpage.s_examples;
           `Pre "  ossicli login";
           `Pre
             "  ossicli login --from-web               # already logged in on the website";
           `Pre "  ossicli login --age                    # encrypt to ~/.ssh/id_ed25519";
           `Pre "  pass show doggo | ossicli login --with-token";
         ])
    Term.(
      const run $ with_token $ age $ identity $ recipients $ passphrase $ no_verify
      $ from_web $ domain)

let logout_cmd =
  let run () =
    match Config.load () with
    | Error e -> report_error e
    | Ok cfg -> (
        let age_file =
          Option.map (fun (a : Config.age_ref) -> Config.resolve_relative a.file) cfg.age
        in
        match Config.save { cfg with token = None; token_file = None; age = None } with
        | Error e -> report_error e
        | Ok () ->
            (match age_file with
            | Some f when Filename.dirname f = Config.dir () -> (
                try Sys.remove f with Sys_error _ -> ())
            | _ -> ());
            ok "Removed the saved token from %s" (Config.path ());
            if Util.getenv Config.env_token <> None then
              info "  note: $%s is still set in your environment" Config.env_token;
            exit_ok)
  in
  Cmd.v (Cmd.info "logout" ~doc:"Forget the saved token.") Term.(const run $ const ())

(* ---------- modes ---------- *)

let mcp_cmd =
  let run () =
    let ctx =
      Mcp.create (fun () -> Result.map fst (Config.client ~interactive:false ()))
    in
    Mcp.serve ctx;
    exit_ok
  in
  Cmd.v
    (Cmd.info "mcp" ~doc:"Run the Model Context Protocol server on stdio."
       ~man:
         [
           `S Manpage.s_description;
           `P
             "Speaks MCP (JSON-RPC 2.0 over stdin/stdout) so AI agents can upload, list \
              and manage files. It never prompts: provide the token via \
              $(b,DOGGO_TOKEN), $(b,DOGGO_TOKEN_FILE), or a config file whose token \
              needs no passphrase.";
           `S Manpage.s_examples;
           `Pre "  claude mcp add ossicli -- ossicli mcp";
         ])
    Term.(const run $ const ())

let run_tui () =
  if not Tui.available then Tui.run ~api:(Api.create ()) ()
  else
    match Config.client ~interactive:true () with
    | Ok (api, _) -> Tui.run ~api ()
    | Error _ when Prompt.interactive () -> (
        (* First run: offer to log in right here. *)
        info "Welcome to ossicli! You need a doggo.ninja token to continue.";
        info
          "(Already logged in on the website? Quit and run `ossicli login --from-web`.)";
        match read_token ~with_token:false with
        | Error e -> report_error e
        | Ok raw -> (
            match Config.validate_token raw with
            | Error e -> report_error e
            | Ok token -> (
                let api = Api.create ~token () in
                match Api.me api with
                | Error e -> api_error e
                | Ok u -> (
                    ok "Logged in as %s" u.name;
                    match store_token Plain token with
                    | Error e -> report_error e
                    | Ok how ->
                        info
                          "  stored in %s, %s (run `ossicli login --age` to encrypt it)"
                          (Config.path ()) how;
                        Tui.run ~api ()))))
    | Error msg -> report_error msg

let tui_cmd =
  Cmd.v
    (Cmd.info "tui" ~doc:"Open the interactive terminal UI.")
    Term.(const run_tui $ const ())

let agent_arg =
  let all = ("all", `All) :: List.map (fun id -> (id, `Agent id)) Skill.ids in
  Arg.(
    value
    & opt_all (enum all) []
    & info [ "a"; "agent" ] ~docv:"AGENT"
        ~doc:
          (Printf.sprintf
             "Agent to target: %s, or $(b,all). Repeatable. Defaults to every agent \
              detected on this machine."
             (String.concat ", " (List.map (Printf.sprintf "$(b,%s)") Skill.ids))))

let skills_dir_arg =
  Arg.(
    value
    & opt (some string) None
    & info [ "dir" ] ~docv:"DIR"
        ~doc:"Use this skills directory instead (the skill goes in $(docv)/ossicli/).")

(* Resolve --agent/--dir into (label, skills directory) targets. *)
let skill_targets agents dir =
  match dir with
  | Some d -> Ok [ (Util.expand_tilde d, Util.expand_tilde d) ]
  | None -> (
      let chosen =
        if List.mem `All agents then Skill.agents
        else
          match agents with
          | [] -> List.filter (fun (a : Skill.agent) -> a.detect ()) Skill.agents
          | l -> List.filter_map (function `Agent id -> Skill.find id | `All -> None) l
      in
      match chosen with
      | [] ->
          Error
            (Printf.sprintf
               "No supported agent detected (%s). Choose one with --agent, e.g. `ossicli \
                skill install --agent claude`."
               (String.concat ", "
                  (List.map (fun (a : Skill.agent) -> a.title) Skill.agents)))
      | l -> Ok (List.map (fun (a : Skill.agent) -> (a.title, a.skills_dir ())) l))

let skill_install_cmd =
  let run agents dir =
    match skill_targets agents dir with
    | Error e -> report_error e
    | Ok targets ->
        let failed = ref false in
        List.iter
          (fun (label, sdir) ->
            match Skill.install sdir with
            | Ok (f, `Installed) -> ok "%s: installed %s" label f
            | Ok (f, `Updated) -> ok "%s: updated %s" label f
            | Ok (f, `Unchanged) -> ok "%s: up to date (%s)" label f
            | Error e ->
                failed := true;
                prerr_endline (paint "1;31" "error:" ^ " " ^ label ^ ": " ^ e))
          targets;
        let hints =
          List.filter_map
            (fun (label, _) ->
              List.find_opt (fun (a : Skill.agent) -> a.title = label) Skill.agents)
            targets
        in
        if hints <> [] then (
          info
            "\nTo let these agents call ossicli directly, also register the MCP server:";
          List.iter (fun (a : Skill.agent) -> info "  %-12s %s" a.title a.mcp_hint) hints);
        if !failed then exit_failure else exit_ok
  in
  Cmd.v
    (Cmd.info "install"
       ~doc:"Install the skill for Claude Code, Codex and/or Antigravity."
       ~man:
         [
           `S Manpage.s_description;
           `P "Writes SKILL.md into each agent's global skills directory:";
           `I ("claude", "~/.claude/skills/ossicli/ (or \\$CLAUDE_CONFIG_DIR/skills)");
           `I ("codex", "~/.agents/skills/ossicli/");
           `I ("agy", "~/.gemini/config/skills/ossicli/ (Antigravity app, IDE and CLI)");
           `S Manpage.s_examples;
           `Pre "  ossicli skill install                 # every detected agent";
           `Pre "  ossicli skill install -a claude -a codex";
         ])
    Term.(const run $ agent_arg $ skills_dir_arg)

let skill_uninstall_cmd =
  let run agents dir =
    let agents = if agents = [] && dir = None then [ `All ] else agents in
    match skill_targets agents dir with
    | Error e -> report_error e
    | Ok targets ->
        let failed = ref false in
        List.iter
          (fun (label, sdir) ->
            match Skill.uninstall sdir with
            | Ok (f, `Removed) -> ok "%s: removed %s" label f
            | Ok (_, `Absent) -> info "%s: not installed" label
            | Error e ->
                failed := true;
                prerr_endline (paint "1;31" "error:" ^ " " ^ label ^ ": " ^ e))
          targets;
        if !failed then exit_failure else exit_ok
  in
  Cmd.v
    (Cmd.info "uninstall"
       ~doc:"Remove the skill (from every agent unless --agent is given).")
    Term.(const run $ agent_arg $ skills_dir_arg)

let skill_status_cmd =
  let run json =
    let rows =
      List.map
        (fun (a : Skill.agent) ->
          let dir = a.skills_dir () in
          let st =
            match Skill.status dir with
            | Skill.Missing -> "not installed"
            | Up_to_date -> "installed"
            | Outdated -> "outdated (run `ossicli skill install`)"
            | Nix_managed -> "installed (managed by Nix)"
          in
          (a, Skill.target_file dir, st, a.detect ()))
        Skill.agents
    in
    if json then
      print_json
        (`List
           (List.map
              (fun ((a : Skill.agent), path, st, detected) ->
                `Assoc
                  [
                    ("agent", `String a.id);
                    ("path", `String path);
                    ("status", `String st);
                    ("detected", `Bool detected);
                  ])
              rows))
    else
      List.iter
        (fun ((a : Skill.agent), path, st, detected) ->
          Printf.printf "%-12s %-40s %s%s\n" a.title st path
            (if detected then "" else "  (agent not detected)"))
        rows;
    exit_ok
  in
  Cmd.v
    (Cmd.info "status" ~doc:"Show where the skill is installed.")
    Term.(const run $ json_arg)

let skill_cmd =
  let show =
    Term.(
      const (fun () ->
          print_string Skill.contents;
          exit_ok)
      $ const ())
  in
  Cmd.group ~default:show
    (Cmd.info "skill"
       ~doc:
         "Print the agent skill (SKILL.md), or install it for Claude Code, Codex or \
          Antigravity.")
    [ skill_install_cmd; skill_uninstall_cmd; skill_status_cmd ]

(* ---------- S3 gateway ---------- *)

let listen_arg =
  Arg.(
    value & opt string "127.0.0.1:9000"
    & info [ "l"; "listen" ] ~docv:"HOST:PORT" ~doc:"Address to listen on.")

let bucket_arg =
  Arg.(
    value & opt string "doggo"
    & info [ "bucket" ] ~docv:"NAME" ~doc:"Bucket name to expose.")

let s3_snippets ~endpoint ~bucket (c : Sigv4.credentials) =
  let ak = c.access_key and sk = c.secret_key in
  [
    ( "rclone",
      [
        Printf.sprintf
          "rclone config create doggo s3 provider=Other endpoint=%s access_key_id=%s \\\n\
          \    secret_access_key=%s force_path_style=true no_check_bucket=true"
          endpoint ak sk;
        Printf.sprintf "rclone ls doggo:%s" bucket;
        Printf.sprintf "rclone mount doggo:%s ~/doggo --vfs-cache-mode writes   # FUSE"
          bucket;
      ] );
    ( "aws-cli",
      [
        Printf.sprintf
          "AWS_ACCESS_KEY_ID=%s AWS_SECRET_ACCESS_KEY=%s aws --endpoint-url %s --region \
           us-east-1 s3 ls s3://%s/"
          ak sk endpoint bucket;
      ] );
    ( "s3fs",
      [
        Printf.sprintf "echo %s:%s > ~/.passwd-s3fs && chmod 600 ~/.passwd-s3fs" ak sk;
        Printf.sprintf
          "s3fs %s ~/doggo -o url=%s -o use_path_request_style -o \
           passwd_file=~/.passwd-s3fs -o umask=022"
          bucket endpoint;
      ] );
    ( "mountpoint-s3",
      [
        Printf.sprintf
          "AWS_ACCESS_KEY_ID=%s AWS_SECRET_ACCESS_KEY=%s mount-s3 %s ~/doggo \
           --endpoint-url %s --force-path-style"
          ak sk bucket endpoint;
      ] );
  ]

let endpoint_of_listen listen =
  match Httpd.parse_listen listen with
  | Ok (addr, port) ->
      let host = Unix.string_of_inet_addr addr in
      let host = if String.contains host ':' then "[" ^ host ^ "]" else host in
      Printf.sprintf "http://%s:%d" host port
  | Error _ -> "http://" ^ listen

let s3_serve_term =
  let no_auth =
    Arg.(
      value & flag
      & info [ "no-auth" ]
          ~doc:
            "Accept unsigned requests. Only allowed on loopback addresses; any local \
             user or process could then use your token through the gateway.")
  in
  let read_only =
    Arg.(
      value & flag & info [ "read-only" ] ~doc:"Reject uploads, overwrites and deletes.")
  in
  let ignore_macos_metadata =
    Arg.(
      value & flag
      & info [ "ignore-macos-metadata" ]
          ~doc:
            "Accept writes of the metadata files macOS puts on mounted volumes ($(b,._*) \
             AppleDouble files, $(b,.DS_Store), $(b,.Trashes) and the like) without \
             uploading them. Use this when the bucket is mounted in Finder, where each \
             of them would otherwise become a public file.")
  in
  let ttl =
    Arg.(
      value & opt float 15.
      & info [ "cache-ttl" ] ~docv:"SECONDS"
          ~doc:
            "How long a listing of your files is reused before asking doggo.ninja again.")
  in
  let quiet = Arg.(value & flag & info [ "q"; "quiet" ] ~doc:"Don't log requests.") in
  let run listen bucket no_auth read_only ignore_macos_metadata ttl quiet =
    match Httpd.parse_listen listen with
    | Error e -> report_error e
    | Ok (addr, port) when no_auth && not (Httpd.is_loopback addr) ->
        ignore (addr, port);
        report_error "refusing to serve without authentication on a non-loopback address"
    | Ok (addr, port) -> (
        let creds =
          if no_auth then Ok None
          else Result.map (fun (c, _) -> Some c) (S3.load_credentials ~create:true)
        in
        match creds with
        | Error e -> report_error e
        | Ok creds ->
            with_api (fun api ->
                let log =
                  if quiet then None
                  else Some (fun line -> prerr_endline (paint "2" line))
                in
                match
                  S3.create ?log ~read_only ~ignore_macos_metadata ~ttl ~bucket ~creds api
                with
                | Error e -> report_error e
                | Ok gw -> (
                    ignore (Thread.create S3.prune gw);
                    let ready actual_port =
                      let endpoint =
                        endpoint_of_listen
                          (Printf.sprintf "%s:%d"
                             (Unix.string_of_inet_addr addr)
                             actual_port)
                      in
                      ok "S3 gateway for doggo.ninja at %s (bucket %S%s%s)" endpoint
                        bucket
                        (if read_only then ", read-only" else "")
                        (if ignore_macos_metadata then ", ignoring macOS metadata" else "");
                      (match creds with
                      | Some c ->
                          info
                            "  access key %s; run `ossicli s3 credentials` for the \
                             secret and client setup"
                            c.access_key
                      | None ->
                          info "  %s" (paint "33" "authentication disabled (--no-auth)"));
                      info
                        "  objects are your files by name; anything written here is \
                         PUBLIC on doggo.ninja";
                      info "  Ctrl-C to stop"
                    in
                    match Httpd.serve ~addr ~port ~ready (S3.handle gw) with
                    | Ok () -> exit_ok
                    | Error e -> report_error e)))
  in
  Term.(
    const run $ listen_arg $ bucket_arg $ no_auth $ read_only $ ignore_macos_metadata
    $ ttl $ quiet)

let s3_serve_cmd =
  Cmd.v
    (Cmd.info "serve" ~doc:"Run the S3-compatible gateway (the default for `ossicli s3`).")
    s3_serve_term

let s3_credentials_cmd =
  let rotate =
    Arg.(value & flag & info [ "rotate" ] ~doc:"Replace the credentials with new ones.")
  in
  let run listen bucket rotate json =
    (if rotate then try Sys.remove (S3.credentials_path ()) with Sys_error _ -> ());
    match S3.load_credentials ~create:true with
    | Error e -> report_error e
    | Ok (c, source) ->
        let endpoint = endpoint_of_listen listen in
        let where =
          match source with
          | `Env -> "$OSSICLI_S3_ACCESS_KEY / $OSSICLI_S3_SECRET_KEY"
          | `File p -> p ^ " (mode 600)"
          | `Created p -> p ^ " (just created, mode 600)"
        in
        (if json then
           print_json
             (`Assoc
                [
                  ("endpoint", `String endpoint);
                  ("bucket", `String bucket);
                  ("region", `String "us-east-1");
                  ("access_key_id", `String c.access_key);
                  ("secret_access_key", `String c.secret_key);
                ])
         else
           let row k v =
             Printf.printf "%s  %s\n" (paint ~out:true "2" (Printf.sprintf "%-17s" k)) v
           in
           row "endpoint" endpoint;
           row "bucket" bucket;
           row "region" "us-east-1 (any value works)";
           row "access key id" c.access_key;
           row "secret access key" c.secret_key;
           row "stored in" where;
           List.iter
             (fun (tool, lines) ->
               Printf.printf "\n%s\n" (paint ~out:true "1" tool);
               List.iter (fun l -> Printf.printf "  %s\n" l) lines)
             (s3_snippets ~endpoint ~bucket c));
        exit_ok
  in
  Cmd.v
    (Cmd.info "credentials"
       ~doc:"Show (or create) the gateway's S3 credentials and client setup.")
    Term.(const run $ listen_arg $ bucket_arg $ rotate $ json_arg)

let s3_cmd =
  Cmd.group ~default:s3_serve_term
    (Cmd.info "s3"
       ~doc:
         "Serve your files over an S3-compatible API (for rclone, FUSE mounts, aws-cli, \
          ...)."
       ~man:
         [
           `S Manpage.s_description;
           `P
             "Runs a local S3 endpoint backed by doggo.ninja, so tools that speak S3 can \
              use your files: rclone (including $(b,rclone mount) for a FUSE \
              filesystem), aws-cli, s3fs, mountpoint-s3 and the AWS SDKs.";
           `P
             "Object keys are the files' original names. Overwriting a key replaces the \
              file in place, keeping its URL; copies and renames upload a new file (new \
              URL). Requests are authenticated with AWS Signature V4 using credentials \
              from $(b,ossicli s3 credentials).";
           `S Manpage.s_examples;
           `Pre "  ossicli s3                          # serve on 127.0.0.1:9000";
           `Pre "  ossicli s3 credentials              # keys + rclone/aws/s3fs setup";
           `Pre "  rclone mount doggo:doggo ~/doggo --vfs-cache-mode writes";
         ])
    [ s3_serve_cmd; s3_credentials_cmd ]

(* ---------- entry point ---------- *)

let env_docs =
  [
    `S Manpage.s_environment;
    `I
      ("$(b,DOGGO_TOKEN)", "The doggo.ninja token. Takes precedence over everything else.");
    `I
      ( "$(b,DOGGO_TOKEN_FILE)",
        "Path to a file containing the token, e.g. an agenix/sops-nix secret. Files \
         ending in $(b,.age) are decrypted with age. Must be readable only by you." );
    `I
      ( "$(b,OSSICLI_AGE_IDENTITY)",
        "age/SSH identity used to decrypt $(b,.age) token files." );
    `I
      ("$(b,OSSICLI_CONFIG)", "Config file path (default: ~/.config/ossicli/config.json).");
    `I ("$(b,OSSICLI_API_URL)", "API base URL (default: https://pat.doggo.ninja).");
    `I ("$(b,OSSICLI_CURL), $(b,OSSICLI_AGE)", "Paths to the curl and age executables.");
    `I
      ( "$(b,OSSICLI_GRAPHICS)",
        "TUI image previews: $(b,kitty) (kitty graphics protocol) or $(b,blocks) (via \
         chafa). Detected automatically." );
    `I ("$(b,NO_COLOR)", "Disable colored output.");
  ]

let exits =
  Cmd.Exit.info exit_failure ~doc:"on API, network or file errors."
  :: Cmd.Exit.info exit_auth ~doc:"when no token is configured or it was rejected."
  :: Cmd.Exit.defaults

let main () =
  if not Sys.win32 then Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let default =
    Term.(
      ret
        (const (fun () ->
             if Prompt.interactive () && Util.is_tty Unix.stdout && Tui.available then
               `Ok (run_tui ())
             else `Help (`Auto, None))
        $ const ()))
  in
  let info =
    Cmd.info "ossicli" ~version:Version.v ~exits
      ~doc:"doggo.ninja from your terminal: CLI, TUI, MCP server and S3 gateway"
      ~man:
        ([
           `S Manpage.s_description;
           `P
             "Run $(b,ossicli) with no arguments to open the terminal UI, use the \
              subcommands below for scripting, or run $(b,ossicli mcp) to serve AI \
              agents over MCP.";
           `P "Get started with $(b,ossicli login), then $(b,ossicli upload FILE).";
         ]
        @ env_docs)
  in
  let cmd =
    Cmd.group info ~default
      [
        upload_cmd;
        list_cmd;
        info_cmd;
        download_cmd;
        open_cmd;
        web_cmd;
        replace_cmd;
        delete_cmd;
        whoami_cmd;
        domain_cmd;
        login_cmd;
        logout_cmd;
        tui_cmd;
        mcp_cmd;
        s3_cmd;
        skill_cmd;
      ]
  in
  exit (Cmd.eval' cmd)
