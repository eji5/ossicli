(* Model Context Protocol server over stdio.

   Messages are newline-delimited JSON-RPC 2.0. stdout carries protocol
   messages only; diagnostics go to stderr. The token is resolved lazily, so
   a client can connect and list tools even before ossicli is logged in. Tool
   calls then explain how to fix the configuration. *)

let ( let* ) = Result.bind
let supported_versions = [ "2025-11-25"; "2025-06-18"; "2025-03-26"; "2024-11-05" ]

let instructions =
  "Tools for doggo.ninja, a file host. Uploaded files are PUBLIC: anyone with the URL \
   can download them, so never upload secrets, credentials or private data unless the \
   user explicitly asks you to. Ask the user before deleting or replacing files. File \
   identifiers are short names such as `UADWzr.png`; full doggo.ninja URLs are accepted \
   too."

type ctx = { get_api : unit -> (Api.t, string) result; mutable api : Api.t option }

let create get_api = { get_api; api = None }

let api ctx =
  match ctx.api with
  | Some a -> Ok a
  | None ->
      let* a = ctx.get_api () in
      ctx.api <- Some a;
      Ok a

(* ---------- Arguments ---------- *)

let field = Api.field

let arg_string args name =
  match field name args with
  | Some (`String s) when String.trim s <> "" -> Some s
  | _ -> None

let arg_int args name =
  match field name args with
  | Some (`Int i) -> Some i
  | Some (`Float f) -> Some (int_of_float f)
  | Some (`String s) -> int_of_string_opt (String.trim s)
  | _ -> None

let arg_bool args name = match field name args with Some (`Bool b) -> b | _ -> false

let required args name =
  match arg_string args name with
  | Some s -> Ok s
  | None -> Error (Printf.sprintf "missing required argument `%s`" name)

let local_path p =
  let p = Util.expand_path p in
  if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p

type source = Path of string | Data of string * string (* default name, contents *)

let content_source args =
  match
    (arg_string args "path", field "content" args, arg_string args "content_base64")
  with
  | Some p, None, None -> Ok (Path (local_path p))
  | None, Some (`String c), None -> Ok (Data ("upload.txt", c))
  | None, None, Some b -> Ok (Data ("upload.bin", Util.base64_decode b))
  | None, None, None ->
      Error "provide exactly one of `path`, `content` or `content_base64`"
  | _ -> Error "provide only one of `path`, `content` or `content_base64`"

let with_source args
    ~(on_path : ?original_name:string -> ?mime_type:string -> string -> 'a)
    ~(on_data : name:string -> ?mime_type:string -> string -> 'a) =
  let* src = content_source args in
  let mime_type = arg_string args "mime_type" in
  let filename = arg_string args "filename" in
  Ok
    (match src with
    | Path p -> on_path ?original_name:filename ?mime_type p
    | Data (default, contents) ->
        on_data ~name:(Option.value filename ~default) ?mime_type contents)

let api_result r = Result.map_error Api.error_to_string r

(* ---------- Tools ---------- *)

type tool = {
  name : string;
  title : string;
  description : string;
  input_schema : Yojson.Safe.t;
  read_only : bool;
  destructive : bool;
  idempotent : bool;
  run : ctx -> Yojson.Safe.t -> (Yojson.Safe.t, string) result;
}

let prop ?(typ = "string") ?enum ?default description : Yojson.Safe.t =
  `Assoc
    ([ ("type", `String typ); ("description", `String description) ]
    @ (match enum with
      | Some e -> [ ("enum", `List (List.map (fun s -> `String s) e)) ]
      | None -> [])
    @ match default with Some d -> [ ("default", d) ] | None -> [])

let schema ?(required = []) props : Yojson.Safe.t =
  `Assoc
    [
      ("type", `String "object");
      ("properties", `Assoc props);
      ("required", `List (List.map (fun s -> `String s) required));
      ("additionalProperties", `Bool false);
    ]

let source_props =
  [
    ("path", prop "Path of a local file to upload. Relative paths are resolved against the server's working directory; prefer absolute paths.");
    ("content", prop "UTF-8 text to upload as the file's contents (instead of `path`).");
    ("content_base64", prop "Base64-encoded binary contents to upload (instead of `path`).");
    ("filename", prop "File name to record on doggo.ninja, e.g. `notes.md`. Defaults to the basename of `path`. Its extension picks the MIME type unless `mime_type` is given.");
    ("mime_type", prop "Explicit MIME type, e.g. `image/png`.");
  ]
[@@ocamlformat "disable"]

let short_name_prop =
  ("short_name", prop "The file's short name (e.g. `UADWzr.png`) or its full URL.")

let file_json f = Api.file_to_json f

let tools =
  [
    {
      name = "upload_file";
      title = "Upload file";
      description =
        "Upload a file to doggo.ninja and get its public URL. Provide exactly one of \
         `path`, `content` or `content_base64`. The file becomes publicly accessible to \
         anyone with the URL.";
      input_schema = schema source_props;
      read_only = false;
      destructive = false;
      idempotent = false;
      run =
        (fun ctx args ->
          let* api = api ctx in
          let* r =
            with_source args
              ~on_path:(fun ?original_name ?mime_type p ->
                Api.upload ?original_name ?mime_type api p)
              ~on_data:(fun ~name ?mime_type c ->
                Api.upload_string ?mime_type api ~name c)
          in
          let* f = api_result r in
          Ok (file_json f));
    };
    {
      name = "list_files";
      title = "List files";
      description =
        "List your uploaded files, newest first. Use `search` to filter by name \
         (case-insensitive substring); searching scans all files.";
      input_schema =
        schema
          [
            ( "limit",
              prop ~typ:"integer" ~default:(`Int 50)
                "Maximum number of files to return. 0 returns all files (can be slow)." );
            ( "search",
              prop "Only return files whose original or short name contains this text." );
          ];
      read_only = true;
      destructive = false;
      idempotent = true;
      run =
        (fun ctx args ->
          let* api = api ctx in
          let limit = Option.value (arg_int args "limit") ~default:50 in
          let search = arg_string args "search" in
          let count = match search with Some _ -> None | None -> Some limit in
          let* files = api_result (Api.list_files ?count api) in
          let files =
            match search with
            | Some q -> List.filter (Api.matches q) files
            | None -> files
          in
          let files =
            if limit > 0 then List.filteri (fun i _ -> i < limit) files else files
          in
          Ok
            (`Assoc
               [
                 ("files", `List (List.map file_json files));
                 ("count", `Int (List.length files));
               ]));
    };
    {
      name = "get_file";
      title = "Get file info";
      description =
        "Get metadata (URL, name, size, MIME type, hits, last update) for one file.";
      input_schema = schema ~required:[ "short_name" ] [ short_name_prop ];
      read_only = true;
      destructive = false;
      idempotent = true;
      run =
        (fun ctx args ->
          let* api = api ctx in
          let* sn = required args "short_name" in
          let* f = api_result (Api.get_file api sn) in
          Ok (file_json f));
    };
    {
      name = "delete_file";
      title = "Delete file";
      description =
        "Permanently delete a file from doggo.ninja. Its URL stops working. This cannot \
         be undone, so confirm with the user first.";
      input_schema = schema ~required:[ "short_name" ] [ short_name_prop ];
      read_only = false;
      destructive = true;
      idempotent = true;
      run =
        (fun ctx args ->
          let* api = api ctx in
          let* sn = required args "short_name" in
          let sn = Api.normalize_short_name sn in
          let* () = api_result (Api.delete api sn) in
          Ok (`Assoc [ ("deleted", `String sn) ]));
    };
    {
      name = "replace_file";
      title = "Replace file contents";
      description =
        "Replace the contents of an existing file while keeping its URL. Provide exactly \
         one of `path`, `content` or `content_base64`. The old contents are lost.";
      input_schema = schema ~required:[ "short_name" ] (short_name_prop :: source_props);
      read_only = false;
      destructive = true;
      idempotent = true;
      run =
        (fun ctx args ->
          let* api = api ctx in
          let* sn = required args "short_name" in
          let* r =
            with_source args
              ~on_path:(fun ?original_name ?mime_type p ->
                Api.replace ?original_name ?mime_type api sn p)
              ~on_data:(fun ~name ?mime_type c ->
                Api.replace_string ?mime_type api sn ~name c)
          in
          let* f = api_result r in
          Ok (file_json f));
    };
    {
      name = "download_file";
      title = "Download file";
      description = "Download a file from doggo.ninja and save it to a local path.";
      input_schema =
        schema
          ~required:[ "short_name"; "output_path" ]
          [
            short_name_prop;
            ("output_path", prop "Local path to save to. Prefer an absolute path.");
            ( "overwrite",
              prop ~typ:"boolean" ~default:(`Bool false)
                "Overwrite output_path if it exists." );
          ];
      read_only = false;
      destructive = false;
      idempotent = true;
      run =
        (fun ctx args ->
          let* api = api ctx in
          let* sn = required args "short_name" in
          let* out = required args "output_path" in
          let out = local_path out in
          let* () =
            if Sys.file_exists out && not (arg_bool args "overwrite") then
              Error
                (Printf.sprintf "%s already exists (pass overwrite: true to replace it)"
                   out)
            else Ok ()
          in
          let* f = api_result (Api.get_file api sn) in
          let* () = api_result (Api.download api f ~dest:out) in
          Ok (`Assoc [ ("path", `String out); ("file", file_json f) ]));
    };
    {
      name = "whoami";
      title = "Account info";
      description =
        "Show the authenticated doggo.ninja account: username, storage used and \
         preferred domain.";
      input_schema = schema [];
      read_only = true;
      destructive = false;
      idempotent = true;
      run =
        (fun ctx _ ->
          let* api = api ctx in
          let* u = api_result (Api.me api) in
          Ok (Api.user_to_json u));
    };
    {
      name = "set_preferred_domain";
      title = "Set preferred domain";
      description = "Choose which domain new file URLs use.";
      input_schema =
        schema ~required:[ "domain" ]
          [ ("domain", prop ~enum:Api.known_domains "The domain for new URLs.") ];
      read_only = false;
      destructive = false;
      idempotent = true;
      run =
        (fun ctx args ->
          let* api = api ctx in
          let* d = required args "domain" in
          let* () = api_result (Api.set_domain api d) in
          Ok (`Assoc [ ("preferredDomain", `String d) ]));
    };
  ]

let tool_to_json t : Yojson.Safe.t =
  `Assoc
    [
      ("name", `String t.name);
      ("title", `String t.title);
      ("description", `String t.description);
      ("inputSchema", t.input_schema);
      ( "annotations",
        `Assoc
          [
            ("title", `String t.title);
            ("readOnlyHint", `Bool t.read_only);
            ("destructiveHint", `Bool t.destructive);
            ("idempotentHint", `Bool t.idempotent);
            ("openWorldHint", `Bool true);
          ] );
    ]

(* ---------- JSON-RPC ---------- *)

let jsonrpc_result id result : Yojson.Safe.t =
  `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ]

let jsonrpc_error id code message : Yojson.Safe.t =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", id);
      ("error", `Assoc [ ("code", `Int code); ("message", `String message) ]);
    ]

let text_content s : Yojson.Safe.t =
  `List [ `Assoc [ ("type", `String "text"); ("text", `String s) ] ]

let call_tool ctx params =
  match field "name" params with
  | Some (`String name) -> (
      match List.find_opt (fun t -> t.name = name) tools with
      | None -> Error (-32602, Printf.sprintf "Unknown tool: %s" name)
      | Some tool ->
          let args =
            match field "arguments" params with
            | Some (`Assoc _ as a) -> a
            | _ -> `Assoc []
          in
          let outcome =
            try tool.run ctx args
            with e -> Error ("internal error: " ^ Printexc.to_string e)
          in
          Ok
            (match outcome with
            | Ok (`Assoc _ as structured) ->
                `Assoc
                  [
                    ("content", text_content (Yojson.Safe.pretty_to_string structured));
                    ("structuredContent", structured);
                    ("isError", `Bool false);
                  ]
            | Ok other ->
                `Assoc
                  [
                    ("content", text_content (Yojson.Safe.pretty_to_string other));
                    ("isError", `Bool false);
                  ]
            | Error msg ->
                `Assoc [ ("content", text_content msg); ("isError", `Bool true) ]))
  | _ -> Error (-32602, "tools/call requires a tool `name`")

let initialize params : Yojson.Safe.t =
  let requested =
    match field "protocolVersion" params with Some (`String v) -> Some v | _ -> None
  in
  let version =
    match requested with
    | Some v when List.mem v supported_versions -> v
    | _ -> List.hd supported_versions
  in
  `Assoc
    [
      ("protocolVersion", `String version);
      ("capabilities", `Assoc [ ("tools", `Assoc [ ("listChanged", `Bool false) ]) ]);
      ( "serverInfo",
        `Assoc
          [
            ("name", `String "ossicli");
            ("title", `String "ossicli: doggo.ninja");
            ("version", `String Version.v);
          ] );
      ("instructions", `String instructions);
    ]

(* Handle one message; [None] for notifications and responses. *)
let handle ctx (msg : Yojson.Safe.t) : Yojson.Safe.t option =
  let id = field "id" msg in
  let meth = match field "method" msg with Some (`String m) -> Some m | _ -> None in
  let params =
    match field "params" msg with Some (`Assoc _ as p) -> p | _ -> `Assoc []
  in
  match (id, meth) with
  | None, Some _ -> None (* notification: initialized, cancelled, ... *)
  | Some _, None -> None (* a response; this server never sends requests *)
  | None, None -> Some (jsonrpc_error `Null (-32600) "Invalid Request")
  | Some id, Some m -> (
      match m with
      | "initialize" -> Some (jsonrpc_result id (initialize params))
      | "ping" -> Some (jsonrpc_result id (`Assoc []))
      | "tools/list" ->
          Some
            (jsonrpc_result id
               (`Assoc [ ("tools", `List (List.map tool_to_json tools)) ]))
      | "tools/call" -> (
          match call_tool ctx params with
          | Ok r -> Some (jsonrpc_result id r)
          | Error (code, msg) -> Some (jsonrpc_error id code msg))
      | m -> Some (jsonrpc_error id (-32601) (Printf.sprintf "Method not found: %s" m)))

let handle_line ctx line : Yojson.Safe.t option =
  match Yojson.Safe.from_string line with
  | exception Yojson.Json_error e ->
      Some (jsonrpc_error `Null (-32700) ("Parse error: " ^ e))
  | `List batch -> (
      match List.filter_map (handle ctx) batch with [] -> None | rs -> Some (`List rs))
  | msg -> handle ctx msg

let serve ?(ic = stdin) ?(oc = stdout) ctx =
  set_binary_mode_in ic true;
  set_binary_mode_out oc true;
  let rec loop () =
    match In_channel.input_line ic with
    | None -> ()
    | Some line ->
        let line = String.trim line in
        (if line <> "" then
           match handle_line ctx line with
           | None -> ()
           | Some reply ->
               Out_channel.output_string oc (Yojson.Safe.to_string reply);
               Out_channel.output_char oc '\n';
               Out_channel.flush oc);
        loop ()
  in
  loop ()
