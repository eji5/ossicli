open Ossicli

let check_str = Alcotest.(check string)
let check_strs = Alcotest.(check (list string))
let check_bool = Alcotest.(check bool)

(* ---------- helpers ---------- *)

let scratch_dir () =
  let d =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "ossicli-test-%d-%d" (Unix.getpid ()) (Random.bits ()))
  in
  Unix.mkdir d 0o700;
  d

let write path ?(perm = 0o600) contents =
  Out_channel.with_open_bin path (fun oc -> output_string oc contents);
  Unix.chmod path perm

let unsetenv name = Unix.putenv name ""

let with_env vars f =
  let saved =
    List.map (fun (k, _) -> (k, Option.value (Sys.getenv_opt k) ~default:"")) vars
  in
  List.iter (fun (k, v) -> Unix.putenv k v) vars;
  Fun.protect ~finally:(fun () -> List.iter (fun (k, v) -> Unix.putenv k v) saved) f

let sample_file_json ?(short = "UADWzr.png") () =
  Printf.sprintf
    {|{"url":"https://doggo.ninja/%s","shortName":"%s","originalName":"Screen Shot.png","mimeType":"image/png","uncachedHits":2,"updatedAt":1592549269710,"size":12405}|}
    short short

(* A fake transport that records requests and replies from a function. *)
let fake reply =
  let log = ref [] in
  let send (r : Http.request) =
    log := r :: !log;
    Ok (reply r)
  in
  (send, log)

let ok_json body : Http.response = { status = 200; body }

(* ---------- Util ---------- *)

let test_shell_split () =
  check_strs "escaped spaces" [ "/a/My File.png" ] (Util.shell_split "/a/My\\ File.png");
  check_strs "single quotes" [ "/a/b c.png"; "/d" ] (Util.shell_split "'/a/b c.png' /d");
  check_strs "double quotes" [ "x \"y\"" ] (Util.shell_split {|"x \"y\""|});
  check_strs "whitespace" [ "a"; "b" ] (Util.shell_split "  a \n b  ")

let test_parse_paths () =
  let d = scratch_dir () in
  let p = Filename.concat d "with space.txt" in
  write p "x";
  check_strs "literal path with space" [ p ] (Util.parse_paths ("  " ^ p ^ " "));
  check_strs "file url" [ "/tmp/a b.png" ] (Util.parse_paths "file:///tmp/a%20b.png");
  check_strs "empty" [] (Util.parse_paths "   ")

let test_base64 () =
  List.iter
    (fun s -> check_str ("roundtrip " ^ s) s (Util.base64_decode (Util.base64_encode s)))
    [ ""; "f"; "fo"; "foo"; "foob"; "fooba"; "foobar"; "\000\255binary" ];
  check_str "rfc4648" "Zm9vYmFy" (Util.base64_encode "foobar");
  check_str "decode ignores newlines" "foobar" (Util.base64_decode "Zm9v\nYmFy")

let test_human_size () =
  check_str "bytes" "512 B" (Util.human_size 512);
  check_str "kib" "1.5 KiB" (Util.human_size 1536);
  check_str "mib" "577 MiB" (Util.human_size (577 * 1024 * 1024))

let test_sanitize () =
  check_str "escape sequences" "?[31mred" (Util.sanitize "\027[31mred");
  check_str "unicode kept" "naïve 🦴" (Util.sanitize "naïve 🦴");
  check_str "invalid utf8" "a\xef\xbf\xbdb" (Util.sanitize "a\xffb")

let test_expand_vars () =
  with_env
    [ ("OSSICLI_TEST_X", "/run/x") ]
    (fun () ->
      check_str "dollar" "/run/x/agenix" (Util.expand_vars "$OSSICLI_TEST_X/agenix");
      check_str "braces" "/run/x/agenix" (Util.expand_vars "${OSSICLI_TEST_X}/agenix");
      check_str "unknown command kept" "$(rm -rf /)" (Util.expand_vars "$(rm -rf /)"))

(* ---------- Http ---------- *)

let test_curl_config () =
  let r =
    Http.make
      ~headers:[ ("Authorization", "Bearer abc\"def") ]
      ~body:(Http.Upload_file "/tmp/my \"file\".png") "POST"
      "https://pat.doggo.ninja/v1/upload?x=1"
  in
  let c = Http.config_of_request r in
  let has sub =
    let n = String.length sub and m = String.length c in
    let rec go i = i + n <= m && (String.sub c i n = sub || go (i + 1)) in
    go 0
  in
  check_bool "token header quoted" true
    (has {|header = "Authorization: Bearer abc\"def"|});
  check_bool "upload file" true (has {|upload-file = "/tmp/my \"file\".png"|});
  check_bool "upload content type" true
    (has {|header = "Content-Type: application/octet-stream"|});
  check_bool "method" true (has {|request = "POST"|});
  check_bool "status write-out" true (has {|write-out = "\n%{http_code}"|});
  (match Http.validate (Http.make ~headers:[ ("X", "a\nb") ] "GET" "https://x") with
  | Error _ -> ()
  | Ok () -> Alcotest.fail "header injection not rejected");
  Alcotest.(check (option (float 0.01)))
    "progress" (Some 45.3)
    (Http.parse_progress "\r#####   12.0%\r#######  45.3%");
  Alcotest.(check (option string))
    "curl error" (Some "Could not resolve host: nope")
    (Http.curl_error "\r##  \ncurl: (6) Could not resolve host: nope\n")

(* ---------- Api ---------- *)

let test_normalize () =
  check_str "plain" "UADWzr.png" (Api.normalize_short_name "UADWzr.png");
  check_str "url" "UADWzr.png" (Api.normalize_short_name "https://doggo.ninja/UADWzr.png");
  check_str "url with query" "UADWzr.png"
    (Api.normalize_short_name "https://ninja.dog/UADWzr.png?x=1#y");
  check_str "pct" "a%20b%2Fc" (Api.pct_encode "a b/c")

let test_api_requests () =
  let send, log =
    fake (fun r ->
        if Util.ends_with ~suffix:"/v1/me" r.url then
          ok_json
            {|{"id":"x","name":"kognise","admin":true,"usage":10,"preferredDomain":"ninja.dog"}|}
        else if Util.starts_with ~prefix:"https://pat.test/v1/files" r.url then
          ok_json
            ("[" ^ sample_file_json () ^ "," ^ sample_file_json ~short:"b.txt" () ^ "]")
        else ok_json (sample_file_json ()))
  in
  let api = Api.create ~base_url:"https://pat.test/" ~send ~token:"tok" () in
  (match Api.me api with
  | Ok u ->
      check_str "name" "kognise" u.name;
      check_bool "admin" true u.admin
  | Error e -> Alcotest.fail (Api.error_to_string e));
  (match Api.list_files ~count:2 api with
  | Ok fs -> Alcotest.(check int) "two files" 2 (List.length fs)
  | Error e -> Alcotest.fail (Api.error_to_string e));
  let last = List.hd !log in
  check_str "count param" "https://pat.test/v1/files?count=2" last.url;
  check_bool "bearer" true (List.mem ("Authorization", "Bearer tok") last.headers);
  let d = scratch_dir () in
  let p = Filename.concat d "photo one.JPG" in
  write p "jpeg";
  (match Api.upload api p with
  | Ok _ -> ()
  | Error e -> Alcotest.fail (Api.error_to_string e));
  let up = List.hd !log in
  check_str "upload url"
    "https://pat.test/v1/upload?mimeType=image%2Fjpeg&originalName=photo%20one.JPG" up.url;
  check_str "method" "POST" up.meth;
  (match up.body with
  | Http.Upload_file f -> check_str "streams file" p f
  | _ -> Alcotest.fail "body");
  (match Api.delete api "https://doggo.ninja/UADWzr.png" with
  | Ok () ->
      check_str "delete url" "https://pat.test/v1/file/UADWzr.png" (List.hd !log).url
  | Error e -> Alcotest.fail (Api.error_to_string e));
  match Api.set_domain api "ninja.dog" with
  | Ok () -> (
      match (List.hd !log).body with
      | Http.Json j -> check_str "domain body" {|{"domain":"ninja.dog"}|} j
      | _ -> Alcotest.fail "domain body")
  | Error e -> Alcotest.fail (Api.error_to_string e)

let test_api_errors () =
  let send, _ =
    fake (fun _ ->
        {
          Http.status = 401;
          body = {|{"statusCode":401,"error":"Unauthorized","message":"Missing token"}|};
        })
  in
  let api = Api.create ~send ~token:"bad" () in
  (match Api.me api with
  | Error (Api.Unauthorized "Missing token") -> ()
  | _ -> Alcotest.fail "expected Unauthorized");
  let api = Api.create ~send () in
  (match Api.me api with
  | Error Api.No_token -> ()
  | _ -> Alcotest.fail "expected No_token");
  let send, _ = fake (fun _ -> { Http.status = 500; body = "<html>" }) in
  match Api.me (Api.create ~send ~token:"t" ()) with
  | Error (Api.Api_error (500, "server error")) -> ()
  | _ -> Alcotest.fail "expected Api_error"

let test_matches () =
  let f : Api.file =
    {
      url = "";
      short_name = "AbC.png";
      original_name = "Holiday Photo.png";
      mime_type = "";
      size = 0;
      hits = 0;
      updated_at = 0.;
    }
  in
  check_bool "original" true (Api.matches "holiday" f);
  check_bool "short" true (Api.matches "abc" f);
  check_bool "miss" false (Api.matches "xyz" f)

(* ---------- Config ---------- *)

let with_config_dir f =
  let d = scratch_dir () in
  let cfg = Filename.concat d "config.json" in
  with_env
    [ (Config.env_config, cfg); (Config.env_token, ""); (Config.env_token_file, "") ]
    (fun () -> f d cfg)

let resolve () = Config.resolve ~interactive:false ()

let test_token_precedence () =
  with_config_dir (fun d cfg ->
      write cfg {|{"token":"from-config"}|};
      (match resolve () with
      | Ok ("from-config", Config.Config_token _) -> ()
      | _ -> Alcotest.fail "config token");
      let tf = Filename.concat d "tok" in
      write tf "from-file\n";
      with_env
        [ (Config.env_token_file, tf) ]
        (fun () ->
          (match resolve () with
          | Ok ("from-file", Config.Env_token_file _) -> ()
          | _ -> Alcotest.fail "token file");
          with_env
            [ (Config.env_token, " from-env ") ]
            (fun () ->
              match resolve () with
              | Ok ("from-env", Config.Env_token) -> ()
              | _ -> Alcotest.fail "env token")))

let expect_error name = function
  | Ok _ -> Alcotest.fail (name ^ ": expected a refusal")
  | Error _ -> ()

let test_permissions () =
  if Sys.win32 then Alcotest.skip ();
  with_config_dir (fun d cfg ->
      write ~perm:0o644 cfg {|{"token":"secret"}|};
      expect_error "world-readable plaintext config" (resolve ());
      write ~perm:0o640 cfg {|{"token":"secret"}|};
      expect_error "group-readable plaintext config" (resolve ());
      let tf = Filename.concat d "tok" in
      write ~perm:0o644 tf "secret";
      write ~perm:0o644 cfg (Printf.sprintf {|{"token_file":%S}|} tf);
      expect_error "world-readable token file" (resolve ());
      Unix.chmod tf 0o400;
      (match resolve () with
      | Ok ("secret", Config.Config_token_file _) -> ()
      | _ -> Alcotest.fail "0400 token file + 0644 pointer config should work");
      Unix.chmod cfg 0o666;
      expect_error "world-writable config" (resolve ());
      let af = Filename.concat d "token.age" in
      write ~perm:0o644 af "age-encryption.org/v1\n";
      write cfg (Printf.sprintf {|{"age":{"file":%S}}|} af);
      expect_error "world-readable age file" (resolve ()))

let test_save_locks_down () =
  if Sys.win32 then Alcotest.skip ();
  with_config_dir (fun d cfg ->
      Unix.chmod d 0o755;
      (match Config.save { Config.empty with token = Some "abc" } with
      | Ok () -> ()
      | Error e -> Alcotest.fail e);
      Alcotest.(check int) "file 600" 0o600 ((Unix.stat cfg).st_perm land 0o777);
      Alcotest.(check int) "dir 700" 0o700 ((Unix.stat d).st_perm land 0o777);
      match Config.save_secret_file "token.age" "x" with
      | Ok p -> Alcotest.(check int) "secret 600" 0o600 ((Unix.stat p).st_perm land 0o777)
      | Error e -> Alcotest.fail e)

let test_validate_token () =
  (match Config.validate_token "  abc123\n" with
  | Ok "abc123" -> ()
  | _ -> Alcotest.fail "trim");
  expect_error "inner whitespace" (Config.validate_token "abc def");
  expect_error "empty" (Config.validate_token "  ")

(* ---------- Age ---------- *)

let have exe = Util.find_in_path exe <> None

let test_age_roundtrip () =
  if not (have "age" && have "age-keygen") then Alcotest.skip ()
  else
    let d = scratch_dir () in
    let key = Filename.concat d "keys.txt" in
    ignore
      (Sys.command (Printf.sprintf "age-keygen -o %s 2>/dev/null" (Filename.quote key)));
    check_bool "plain identity needs no passphrase" false
      (Age.identity_needs_passphrase key);
    match Age.recipients_for_identity key with
    | Error e -> Alcotest.fail e
    | Ok rs -> (
        match Age.encrypt (Age.Recipients rs) "tok-123\n" with
        | Error e -> Alcotest.fail e
        | Ok ct ->
            let f = Filename.concat d "token.age" in
            write f ct;
            check_bool "recipient file needs no passphrase" false
              (Age.file_needs_passphrase f);
            with_config_dir (fun _ cfg ->
                write cfg (Printf.sprintf {|{"age":{"file":%S,"identity":%S}}|} f key);
                match resolve () with
                | Ok ("tok-123", Config.Config_age _) -> ()
                | Ok (t, _) -> Alcotest.fail ("wrong token " ^ t)
                | Error e -> Alcotest.fail e))

let test_age_detection () =
  let d = scratch_dir () in
  let f = Filename.concat d "p.age" in
  write f "age-encryption.org/v1\n-> scrypt abc 18\nxyz\n--- mac\n";
  check_bool "scrypt stanza" true (Age.file_needs_passphrase f);
  let k = Filename.concat d "id" in
  let body cipher =
    let s = "openssh-key-v1\000" in
    let b = Bytes.create 4 in
    Bytes.set_int32_be b 0 (Int32.of_int (String.length cipher));
    s ^ Bytes.to_string b ^ cipher ^ "rest"
  in
  write k
    ("-----BEGIN OPENSSH PRIVATE KEY-----\n"
    ^ Util.base64_encode (body "aes256-ctr")
    ^ "\n-----END OPENSSH PRIVATE KEY-----\n");
  check_bool "encrypted ssh key" true (Age.identity_needs_passphrase k);
  write k
    ("-----BEGIN OPENSSH PRIVATE KEY-----\n"
    ^ Util.base64_encode (body "none")
    ^ "\n-----END OPENSSH PRIVATE KEY-----\n");
  check_bool "plain ssh key" false (Age.identity_needs_passphrase k);
  with_config_dir (fun _ cfg ->
      write cfg (Printf.sprintf {|{"age":{"file":%S}}|} f);
      match resolve () with
      | Error msg -> check_bool "explains non-interactive" true (String.length msg > 20)
      | Ok _ -> Alcotest.fail "must not prompt in non-interactive mode")

(* ---------- MCP ---------- *)

let mcp_ctx () =
  let send, log =
    fake (fun r ->
        if Util.ends_with ~suffix:"/v1/me" r.url then
          ok_json
            {|{"id":"x","name":"kognise","admin":false,"usage":10,"preferredDomain":"doggo.ninja"}|}
        else if r.meth = "GET" && Util.ends_with ~suffix:"/v1/files" r.url then
          ok_json
            ("[" ^ sample_file_json () ^ "," ^ sample_file_json ~short:"notes.md" () ^ "]")
        else if r.meth = "POST" then (
          (match r.body with
          | Http.Upload_file p ->
              check_str "uploaded content" "hello" (Result.get_ok (Util.read_file p))
          | _ -> ());
          { Http.status = 201; body = sample_file_json ~short:"new.txt" () })
        else ok_json (sample_file_json ()))
  in
  (Mcp.create (fun () -> Ok (Api.create ~send ~token:"t" ())), log)

let rpc ctx s = Option.map Yojson.Safe.to_string (Mcp.handle_line ctx s)

let member path j =
  List.fold_left (fun j k -> Option.value (Api.field k j) ~default:`Null) j path

let test_mcp_initialize () =
  let ctx, _ = mcp_ctx () in
  let reply v =
    Mcp.handle_line ctx
      (Printf.sprintf
         {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":%S,"capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|}
         v)
    |> Option.get
  in
  check_str "echo supported" "\"2025-06-18\""
    (Yojson.Safe.to_string (member [ "result"; "protocolVersion" ] (reply "2025-06-18")));
  check_str "fallback to latest" "\"2025-11-25\""
    (Yojson.Safe.to_string (member [ "result"; "protocolVersion" ] (reply "1999-01-01")));
  Alcotest.(check (option string))
    "notification ignored" None
    (rpc ctx {|{"jsonrpc":"2.0","method":"notifications/initialized"}|});
  check_bool "parse error" true
    (match Mcp.handle_line ctx "{nope" with
    | Some j -> member [ "error"; "code" ] j = `Int (-32700)
    | None -> false);
  check_bool "unknown method" true
    (match Mcp.handle_line ctx {|{"jsonrpc":"2.0","id":2,"method":"nope"}|} with
    | Some j -> member [ "error"; "code" ] j = `Int (-32601)
    | None -> false)

let test_mcp_tools () =
  let ctx, log = mcp_ctx () in
  let tools =
    match Mcp.handle_line ctx {|{"jsonrpc":"2.0","id":1,"method":"tools/list"}|} with
    | Some j -> ( match member [ "result"; "tools" ] j with `List l -> l | _ -> [])
    | None -> []
  in
  let names = List.map (fun t -> Yojson.Safe.Util.(to_string (member "name" t))) tools in
  check_strs "tools"
    [
      "upload_file";
      "list_files";
      "get_file";
      "delete_file";
      "replace_file";
      "download_file";
      "whoami";
      "set_preferred_domain";
    ]
    names;
  let call name args =
    Mcp.handle_line ctx
      (Printf.sprintf
         {|{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":%S,"arguments":%s}}|}
         name args)
    |> Option.get
  in
  let r = call "upload_file" {|{"content":"hello","filename":"hi.txt"}|} in
  check_bool "upload ok" true (member [ "result"; "isError" ] r = `Bool false);
  check_str "structured url" "\"https://doggo.ninja/new.txt\""
    (Yojson.Safe.to_string (member [ "result"; "structuredContent"; "url" ] r));
  check_bool "upload named" true
    (Util.ends_with ~suffix:"mimeType=text%2Fplain&originalName=hi.txt" (List.hd !log).url);
  let r = call "list_files" {|{"search":"notes"}|} in
  check_str "search filters" "1"
    (Yojson.Safe.to_string (member [ "result"; "structuredContent"; "count" ] r));
  let r = call "upload_file" {|{}|} in
  check_bool "missing source is a tool error" true
    (member [ "result"; "isError" ] r = `Bool true);
  let r = call "delete_file" {|{"short_name":"https://doggo.ninja/UADWzr.png"}|} in
  check_str "delete normalizes" "\"UADWzr.png\""
    (Yojson.Safe.to_string (member [ "result"; "structuredContent"; "deleted" ] r));
  let ctx = Mcp.create (fun () -> Error "No doggo.ninja token configured.") in
  let r =
    Mcp.handle_line ctx
      {|{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"whoami","arguments":{}}}|}
    |> Option.get
  in
  check_bool "auth error is a tool error" true
    (member [ "result"; "isError" ] r = `Bool true)

(* ---------- Skill ---------- *)

let test_skill_install () =
  let d = scratch_dir () in
  (match Skill.install d with
  | Ok (_, `Installed) -> ()
  | _ -> Alcotest.fail "first install");
  check_str "contents" Skill.contents
    (Result.get_ok
       (Util.read_file (Filename.concat (Filename.concat d "ossicli") "SKILL.md")));
  (match Skill.install d with
  | Ok (_, `Unchanged) -> ()
  | _ -> Alcotest.fail "idempotent");
  write (Skill.target_file d) "old";
  check_bool "outdated" true (Skill.status d = Skill.Outdated);
  (match Skill.install d with Ok (_, `Updated) -> () | _ -> Alcotest.fail "update");
  (match Skill.uninstall d with Ok (_, `Removed) -> () | _ -> Alcotest.fail "uninstall");
  check_bool "removed" false (Sys.file_exists (Skill.target_file d));
  check_bool "frontmatter" true
    (Util.starts_with ~prefix:"---\nname: ossicli\n" Skill.contents);
  with_env
    [ ("HOME", d); ("USERPROFILE", d); ("CLAUDE_CONFIG_DIR", "") ]
    (fun () ->
      let dir id = (Option.get (Skill.find id)).skills_dir () in
      let ( / ) = Filename.concat in
      check_str "claude" (d / ".claude" / "skills") (dir "claude");
      check_str "codex" (d / ".agents" / "skills") (dir "codex");
      check_str "agy" (d / ".gemini" / "config" / "skills") (dir "agy"))

(* ---------- Previews ---------- *)

let kinds lang text =
  Highlight.highlight (Highlight.of_filename lang) text
  |> List.map (List.filter (fun (k, _) -> k <> Highlight.Plain))

let test_highlight () =
  let open Highlight in
  (match kinds "x.ml" "let x = \"hi\" (* note *)\nlet y = 42" with
  | [
   [ (Keyword, "let"); (String, "\"hi\""); (Comment, "(* note *)") ];
   [ (Keyword, "let"); (Number, "42") ];
  ] ->
      ()
  | _ -> Alcotest.fail "ocaml spans");
  check_bool "type variable is not a string" true
    (List.for_all
       (List.for_all (fun (k, _) -> k <> String))
       (kinds "x.ml" "let f (x : 'a) = x"));
  (match kinds "x.c" "/* a\nb */ int x;" with
  | [ [ (Comment, "/* a") ]; [ (Comment, "b */"); (Type, "int") ] ] -> ()
  | _ -> Alcotest.fail "multi-line comment");
  (match kinds "x.diff" "+add\n-del\n@@ -1 +1 @@" with
  | [ [ (Added, _) ]; [ (Removed, _) ]; [ (Heading, _) ] ] -> ()
  | _ -> Alcotest.fail "diff");
  check_bool "unknown extension" true (Highlight.of_filename "x.unknownext" = None)

let test_ansi () =
  match Ansi.parse "\027[38;2;255;0;0mR\027[0m \027[48;5;21mB\n\027[1mX\027[0m\n" with
  | [
   [
     ({ fg = Some (Rgb (255, 0, 0)); _ }, "R");
     (plain, " ");
     ({ bg = Some (Index 21); _ }, "B");
   ];
   [ ({ bold = true; _ }, "X") ];
  ]
    when plain = Ansi.plain ->
      ()
  | l -> Alcotest.failf "ansi: %d lines" (List.length l)

let file ?(name = "x") ?(mime = "") size : Api.file =
  {
    url = "https://doggo.ninja/x";
    short_name = "x";
    original_name = name;
    mime_type = mime;
    size;
    hits = 0;
    updated_at = 0.;
  }

let test_preview_kind () =
  let k = Preview.kind in
  check_bool "png" true (k (file ~mime:"image/png" 1) = Preview.Image);
  check_bool "mp4" true (k (file ~mime:"video/mp4" 1) = Preview.Video);
  check_bool "mp3" true (k (file ~mime:"audio/mpeg" 1) = Preview.Audio);
  check_bool "yaml by extension" true
    (k (file ~name:"d.yaml" ~mime:"application/x-yaml" 1) = Preview.Text);
  check_bool "markdown" true (k (file ~name:"o.md" ~mime:"text/markdown" 1) = Preview.Text);
  check_bool "binary" true
    (k (file ~name:"a.bin" ~mime:"application/octet-stream" 1) = Preview.Other)

let fake_png w h =
  let b = Bytes.make 64 '\000' in
  Bytes.blit_string "\137PNG\r\n\026\n" 0 b 0 8;
  Bytes.set_int32_be b 16 (Int32.of_int w);
  Bytes.set_int32_be b 20 (Int32.of_int h);
  Bytes.to_string b

let test_kitty () =
  Alcotest.(check (pair int int))
    "fit width" (40, 20)
    (Preview.fit ~w:40 ~h:20 (100, 100));
  Alcotest.(check (pair int int))
    "fit height" (20, 10)
    (Preview.fit ~w:40 ~h:10 (100, 100));
  (match Preview.kitty_of_png ~id:5 (fake_png 100 50) ~w:40 ~h:20 with
  | Some k ->
      check_bool "png header" true
        (Util.starts_with ~prefix:"\027_Ga=T,f=100,t=d,i=5," k.transmit);
      Alcotest.(check (pair int int)) "png cells" (40, 10) (k.cols, k.rows)
  | None -> Alcotest.fail "png");
  check_bool "not png" true (Preview.kitty_of_png ~id:1 "GIF89a" ~w:10 ~h:10 = None);
  let chafa_out = "\027_Ga=T,f=32,s=4,v=4,c=2,r=1,m=1,q=2\027\\\027_Gm=0;AAAA\027\\\n" in
  match Preview.kitty_of_chafa ~id:7 chafa_out with
  | Some k ->
      check_bool "id injected" true
        (Util.starts_with ~prefix:"\027_Gi=7,p=1,q=2,C=1,a=T" k.transmit);
      Alcotest.(check (pair int int)) "chafa cells" (2, 1) (k.cols, k.rows);
      check_bool "place" true
        (Preview.kitty_place k = "\027_Ga=p,i=7,p=1,q=2,C=1,c=2,r=1\027\\")
  | None -> Alcotest.fail "chafa"

let test_prefix_download () =
  let c = Http.config_of_request (Http.make ~max_body:10 "GET" "https://doggo.ninja/x") in
  check_bool "fail flag" true (Highlight.find_from c 0 "\nfail\n" <> None);
  check_bool "range" true (Highlight.find_from c 0 {|range = "0-9"|} <> None);
  if Sys.win32 then ()
  else
    match Util.run_capture ~max_stdout:1000 "yes" [] with
    | Ok { truncated; stdout; _ } ->
        check_bool "truncated" true truncated;
        check_bool "stopped early" true (String.length stdout < 200_000)
    | Error _ -> Alcotest.fail "could not run yes"

let test_web_login_script () =
  check_str "script" {|localStorage.setItem("token", "ab\"c\\d"); location.reload();|}
    (Cli.web_login_script "ab\"c\\d")

(* ---------- S3 gateway ---------- *)

let test_sha256 () =
  let h s = Sha256.to_hex (Sha256.digest s) in
  check_str "empty" "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    (h "");
  check_str "abc" "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    (h "abc");
  check_str "two blocks"
    "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
    (h "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq");
  check_str "hmac rfc4231"
    "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
    (Sha256.to_hex (Sha256.hmac ~key:"Jefe" "what do ya want for nothing?"))

(* The "GET Object" example from the AWS S3 SigV4 documentation. *)
let test_sigv4_aws_example () =
  let creds =
    { Sigv4.access_key = "AKIAIOSFODNN7EXAMPLE";
      secret_key = "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY" }
  in
  let req signature =
    { Sigv4.meth = "GET"; raw_path = "/test.txt"; query = [];
      headers =
        [ ("host", "examplebucket.s3.amazonaws.com"); ("range", "bytes=0-9");
          ("x-amz-content-sha256", "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");
          ("x-amz-date", "20130524T000000Z");
          ( "authorization",
            "AWS4-HMAC-SHA256 Credential=AKIAIOSFODNN7EXAMPLE/20130524/us-east-1/s3/aws4_request,SignedHeaders=host;range;x-amz-content-sha256;x-amz-date,Signature="
            ^ signature ) ] }
  in
  check_bool "valid" true
    (Result.is_ok (Sigv4.verify creds (req "f0e8bdb87c964420e857bd35b5d6ed310bd44f0170aba48dd91039c6036bdb41")));
  check_bool "tampered" true
    (Sigv4.verify creds (req "00e8bdb87c964420e857bd35b5d6ed310bd44f0170aba48dd91039c6036bdb41")
     = Error Sigv4.Bad_signature)
[@@ocamlformat "disable"]

let keys_of items =
  List.map (function S3.Key k -> "K:" ^ k | S3.Prefix p -> "P:" ^ p) items

let test_s3_paginate () =
  let keys = [| "a.txt"; "dir/x.png"; "dir/y.png"; "dir/z/w.txt"; "e.txt" |] in
  let items, truncated, _ =
    S3.paginate ~keys ~prefix:"" ~delimiter:"/" ~start:"" ~max_keys:1000
  in
  check_strs "top level" [ "K:a.txt"; "P:dir/"; "K:e.txt" ] (keys_of items);
  check_bool "complete" false truncated;
  let items, _, _ =
    S3.paginate ~keys ~prefix:"dir/" ~delimiter:"/" ~start:"" ~max_keys:1000
  in
  check_strs "inside dir" [ "K:dir/x.png"; "K:dir/y.png"; "P:dir/z/" ] (keys_of items);
  let p1, t1, last = S3.paginate ~keys ~prefix:"" ~delimiter:"/" ~start:"" ~max_keys:2 in
  check_strs "page 1" [ "K:a.txt"; "P:dir/" ] (keys_of p1);
  check_bool "truncated" true t1;
  let p2, t2, _ =
    S3.paginate ~keys ~prefix:"" ~delimiter:"/" ~start:(Option.get last) ~max_keys:2
  in
  check_strs "page 2 skips the prefix" [ "K:e.txt" ] (keys_of p2);
  check_bool "done" false t2

let test_s3_ranges () =
  let r h = S3.parse_range (Some h) 100 in
  check_bool "closed" true (r "bytes=0-9" = `Range (0, 9));
  check_bool "open" true (r "bytes=90-" = `Range (90, 99));
  check_bool "suffix" true (r "bytes=-10" = `Range (90, 99));
  check_bool "clamped" true (r "bytes=95-200" = `Range (95, 99));
  check_bool "past end" true (r "bytes=100-" = `Invalid);
  check_bool "none" true (S3.parse_range None 100 = `Full)

let test_s3_keys () =
  let f sn name updated : Api.file =
    {
      url = "";
      short_name = sn;
      original_name = name;
      mime_type = "";
      size = 1;
      hits = 0;
      updated_at = updated;
    }
  in
  let idx =
    S3.build_index
      [ f "AAA.png" "photo.png" 3.; f "BBB.png" "photo.png" 2.; f "CCC.bin" "" 1. ]
  in
  let key_for sn =
    Hashtbl.fold (fun k (v : Api.file) acc -> if v.short_name = sn then k else acc) idx ""
  in
  check_str "newest keeps the name" "photo.png" (key_for "AAA.png");
  check_str "older duplicate" "photo (BBB).png" (key_for "BBB.png");
  check_str "unnamed" "CCC.bin" (key_for "CCC.bin")

let string_source s =
  let pos = ref 0 in
  fun buf off len ->
    let n = min len (String.length s - !pos) in
    Bytes.blit_string s !pos buf off n;
    pos := !pos + n;
    n

let drain_source src =
  let b = Buffer.create 64 and buf = Bytes.create 7 in
  let rec go () =
    match src buf 0 7 with
    | 0 -> Buffer.contents b
    | n ->
        Buffer.add_subbytes b buf 0 n;
        go ()
  in
  go ()

let test_aws_chunked () =
  let body =
    "5;chunk-signature=abc\r\n\
     hello\r\n\
     6;chunk-signature=def\r\n\
    \ world\r\n\
     0;chunk-signature=0\r\n\
     x-amz-checksum-crc32:AAAA\r\n\
     \r\n"
  in
  check_str "decoded" "hello world"
    (drain_source (Httpd.aws_chunked_source (string_source body)))

(* An in-memory stand-in for Pat and the file host. *)
module Fake_pat = struct
  let files : (string, string * string * float) Hashtbl.t = Hashtbl.create 8
  let counter = ref 0
  let lock = Mutex.create ()

  let json sn =
    let name, data, upd = Hashtbl.find files sn in
    Printf.sprintf
      {|{"url":"https://doggo.test/%s","shortName":"%s","originalName":%s,"mimeType":"text/plain","uncachedHits":0,"updatedAt":%.0f,"size":%d}|}
      sn sn
      (Yojson.Safe.to_string (`String name))
      upd (String.length data)

  let query_param url k =
    match String.index_opt url '?' with
    | None -> None
    | Some i ->
        List.assoc_opt k
          (Sigv4.parse_query (String.sub url (i + 1) (String.length url - i - 1)))

  let path url =
    let u =
      match String.index_opt url '?' with Some i -> String.sub url 0 i | None -> url
    in
    let i = String.index_from u 8 '/' in
    String.sub u i (String.length u - i)

  let send (r : Http.request) : (Http.response, string) result =
    Mutex.protect lock (fun () ->
        incr counter;
        let ok body = Ok { Http.status = 200; body } in
        let p = path r.url in
        match (r.meth, p, r.body) with
        | "GET", "/v1/files", _ ->
            ok
              ("["
              ^ String.concat "," (Hashtbl.fold (fun sn _ acc -> json sn :: acc) files [])
              ^ "]")
        | "POST", "/v1/upload", Http.Upload_file f ->
            let sn = Printf.sprintf "F%04d.txt" !counter in
            let name = Option.value (query_param r.url "originalName") ~default:"" in
            Hashtbl.replace files sn
              (name, Result.get_ok (Util.read_file f), float_of_int !counter);
            Ok { Http.status = 201; body = json sn }
        | "PUT", p, Http.Upload_file f when Util.starts_with ~prefix:"/v1/file/" p ->
            let sn = String.sub p 9 (String.length p - 9) in
            let name, _, _ = Hashtbl.find files sn in
            Hashtbl.replace files sn
              (name, Result.get_ok (Util.read_file f), float_of_int !counter);
            ok (json sn)
        | "DELETE", p, _ when Util.starts_with ~prefix:"/v1/file/" p ->
            Hashtbl.remove files (String.sub p 9 (String.length p - 9));
            ok "{}"
        | "GET", p, _ when Util.starts_with ~prefix:"https://doggo.test/" r.url -> (
            let sn = String.sub p 1 (String.length p - 1) in
            match (Hashtbl.find_opt files sn, r.output) with
            | Some (_, data, _), Http.To_file dest ->
                Out_channel.with_open_bin dest (fun oc -> output_string oc data);
                ok ""
            | _ -> Ok { Http.status = 404; body = "" })
        | _ -> Ok { Http.status = 404; body = {|{"message":"not found"}|} })
end

let test_s3_end_to_end () =
  if Sys.win32 || Util.find_in_path "curl" = None then Alcotest.skip ()
  else
    let d = scratch_dir () in
    with_env [ ("XDG_CACHE_HOME", d); ("XDG_STATE_HOME", d) ] (fun () ->
        let creds = { Sigv4.access_key = "OSSITESTKEY"; secret_key = "s3cr3t/value+with=chars" } in
        let api = Api.create ~base_url:"https://pat.test" ~send:Fake_pat.send ~token:"t" () in
        let gw =
          Result.get_ok
            (S3.create ~bucket:"doggo" ~creds:(Some creds) ~ignore_macos_metadata:true ~ttl:0. api)
        in
        let port = ref 0 and m = Mutex.create () and c = Condition.create () in
        ignore
          (Thread.create
             (fun () ->
               ignore
                 (Httpd.serve ~addr:Unix.inet_addr_loopback ~port:0
                    ~ready:(fun p -> Mutex.protect m (fun () -> port := p; Condition.signal c))
                    (S3.handle gw)))
             ());
        Mutex.protect m (fun () -> while !port = 0 do Condition.wait c m done);
        let base = Printf.sprintf "http://127.0.0.1:%d/doggo/" !port in
        let curl ?(secret = creds.secret_key) ?(signed = true) args =
          let auth =
            if signed then [ "--aws-sigv4"; "aws:amz:us-east-1:s3"; "--user"; creds.access_key ^ ":" ^ secret ]
            else []
          in
          match Util.run_capture "curl" ([ "-s"; "-w"; "\n%{http_code}" ] @ auth @ args) with
          | Ok { stdout; _ } -> (
              match String.rindex_opt stdout '\n' with
              | Some i -> (String.sub stdout 0 i, String.sub stdout (i + 1) (String.length stdout - i - 1))
              | None -> (stdout, ""))
          | Error _ -> ("", "curl failed")
        in
        let body, code = curl [ "-X"; "PUT"; "-H"; "Content-Type: text/plain"; "--data-binary"; "hello world"; base ^ "notes/hello.txt" ] in
        check_str "put" "200" code;
        ignore body;
        check_str "get" "hello world" (fst (curl [ base ^ "notes/hello.txt" ]));
        check_str "range" "hello" (fst (curl [ "-H"; "Range: bytes=0-4"; base ^ "notes/hello.txt" ]));
        let listing, _ = curl [ base ^ "?list-type=2&delimiter=/&prefix=notes/" ] in
        check_bool "listed" true (Highlight.find_from listing 0 "<Key>notes/hello.txt</Key>" <> None);
        let top, _ = curl [ base ^ "?list-type=2&delimiter=/" ] in
        check_bool "common prefix" true (Highlight.find_from top 0 "<Prefix>notes/</Prefix>" <> None);
        ignore (curl [ "-X"; "PUT"; "--data-binary"; "bye"; base ^ "notes/hello.txt" ]);
        check_str "overwrite replaces in place" "bye" (fst (curl [ base ^ "notes/hello.txt" ]));
        check_bool "one file upstream" true (Hashtbl.length Fake_pat.files = 1);
        let _, code = curl [ "-X"; "PUT"; "-H"; "x-amz-copy-source: /doggo/notes/hello.txt"; base ^ "copy.txt" ] in
        check_str "copy" "200" code;
        check_str "copied" "bye" (fst (curl [ base ^ "copy.txt" ]));
        (* multipart *)
        let init, _ = curl [ "-X"; "POST"; base ^ "big.bin?uploads" ] in
        let id = List.hd (S3.xml_values "UploadId" init) in
        let part n data = curl [ "-X"; "PUT"; "--data-binary"; data; Printf.sprintf "%sbig.bin?partNumber=%d&uploadId=%s" base n id ] in
        ignore (part 1 "abc");
        ignore (part 2 "def");
        let _, code =
          curl [ "-X"; "POST"; "--data-binary";
                 "<CompleteMultipartUpload><Part><PartNumber>1</PartNumber></Part><Part><PartNumber>2</PartNumber></Part></CompleteMultipartUpload>";
                 base ^ "big.bin?uploadId=" ^ id ]
        in
        check_str "complete" "200" code;
        check_str "assembled" "abcdef" (fst (curl [ base ^ "big.bin" ]));
        (* auth *)
        check_str "unsigned is rejected" "403" (snd (curl ~signed:false [ base ^ "copy.txt" ]));
        check_str "wrong secret is rejected" "403" (snd (curl ~secret:"nope" [ base ^ "copy.txt" ]));
        (* macOS metadata is accepted but never uploaded *)
        let upstream = Hashtbl.length Fake_pat.files in
        check_str "appledouble put" "200" (snd (curl [ "-X"; "PUT"; "--data-binary"; "xattrs"; base ^ "notes/._hello.txt" ]));
        check_str "ds_store put" "200" (snd (curl [ "-X"; "PUT"; "--data-binary"; "x"; base ^ ".DS_Store" ]));
        check_str "trashes put" "200" (snd (curl [ "-X"; "PUT"; "--data-binary"; "x"; base ^ ".Trashes/501/a.txt" ]));
        check_str "metadata copy" "200" (snd (curl [ "-X"; "PUT"; "-H"; "x-amz-copy-source: /doggo/notes/hello.txt"; base ^ "._copy.txt" ]));
        check_bool "nothing uploaded" true (Hashtbl.length Fake_pat.files = upstream);
        check_str "appledouble absent" "404" (snd (curl [ base ^ "notes/._hello.txt" ]));
        check_bool "lookalike still uploaded" true
          (snd (curl [ "-X"; "PUT"; "--data-binary"; "x"; base ^ "notes/_hello.DS_Store.txt" ]) = "200"
           && Hashtbl.length Fake_pat.files = upstream + 1);
        (* delete *)
        check_str "delete" "204" (snd (curl [ "-X"; "DELETE"; base ^ "copy.txt" ]));
        check_str "gone" "404" (snd (curl [ base ^ "copy.txt" ])))
[@@ocamlformat "disable"]

let () =
  Random.self_init ();
  unsetenv "OSSICLI_AGE_IDENTITY";
  Alcotest.run "ossicli"
    [
      ( "util",
        [
          Alcotest.test_case "shell_split" `Quick test_shell_split;
          Alcotest.test_case "parse_paths" `Quick test_parse_paths;
          Alcotest.test_case "base64" `Quick test_base64;
          Alcotest.test_case "human_size" `Quick test_human_size;
          Alcotest.test_case "sanitize" `Quick test_sanitize;
          Alcotest.test_case "expand_vars" `Quick test_expand_vars;
        ] );
      ("http", [ Alcotest.test_case "curl config" `Quick test_curl_config ]);
      ( "api",
        [
          Alcotest.test_case "normalize" `Quick test_normalize;
          Alcotest.test_case "requests" `Quick test_api_requests;
          Alcotest.test_case "errors" `Quick test_api_errors;
          Alcotest.test_case "matches" `Quick test_matches;
        ] );
      ( "config",
        [
          Alcotest.test_case "token precedence" `Quick test_token_precedence;
          Alcotest.test_case "permissions" `Quick test_permissions;
          Alcotest.test_case "save locks down" `Quick test_save_locks_down;
          Alcotest.test_case "validate token" `Quick test_validate_token;
        ] );
      ( "age",
        [
          Alcotest.test_case "detection" `Quick test_age_detection;
          Alcotest.test_case "roundtrip" `Quick test_age_roundtrip;
        ] );
      ( "mcp",
        [
          Alcotest.test_case "initialize" `Quick test_mcp_initialize;
          Alcotest.test_case "tools" `Quick test_mcp_tools;
        ] );
      ("skill", [ Alcotest.test_case "install" `Quick test_skill_install ]);
      ("web", [ Alcotest.test_case "login script" `Quick test_web_login_script ]);
      ( "s3",
        [
          Alcotest.test_case "sha256" `Quick test_sha256;
          Alcotest.test_case "sigv4 aws example" `Quick test_sigv4_aws_example;
          Alcotest.test_case "paginate" `Quick test_s3_paginate;
          Alcotest.test_case "ranges" `Quick test_s3_ranges;
          Alcotest.test_case "keys" `Quick test_s3_keys;
          Alcotest.test_case "aws-chunked" `Quick test_aws_chunked;
          Alcotest.test_case "end to end" `Quick test_s3_end_to_end;
        ] );
      ( "preview",
        [
          Alcotest.test_case "highlight" `Quick test_highlight;
          Alcotest.test_case "ansi" `Quick test_ansi;
          Alcotest.test_case "kind" `Quick test_preview_kind;
          Alcotest.test_case "kitty" `Quick test_kitty;
          Alcotest.test_case "prefix download" `Quick test_prefix_download;
        ] );
    ]
