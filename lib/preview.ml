(* File previews for the TUI.

   - Text and code: the first 256 KiB, syntax-highlighted ([Highlight]).
   - Images: real pixels via the kitty graphics protocol (kitty, Ghostty,
     WezTerm), otherwise colored Unicode blocks rendered by `chafa`.
   - Video: a thumbnail frame (`ffmpeg`) plus media details (`ffprobe`), both
     read straight from the URL without downloading the whole file.
   - Audio: media details.

   chafa and ffmpeg are optional: without them, previews degrade to
   metadata and a hint. Everything here runs on worker threads; the TUI
   only renders the results. *)

let ( let* ) = Result.bind
let ( // ) = Filename.concat
let text_limit = 256 * 1024
let image_limit = 32 * 1024 * 1024

type kind = Text | Image | Video | Audio | Other

type content =
  | Code of { lang : string option; lines : Highlight.span list array; truncated : bool }
  | Picture of { path : string }
  | Media of {
      info : (string * string) list;
      thumb : string option;
      note : string option;
    }
  | Unavailable of string

let text_mimes =
  [ "application/json"; "application/xml"; "application/yaml"; "application/toml";
    "application/javascript"; "application/x-sh"; "application/sql"; "image/svg+xml" ]
[@@ocamlformat "disable"]

let text_exts =
  [ "txt"; "log"; "csv"; "tsv"; "env"; "gitignore"; "dockerfile"; "makefile"; "cmake";
    "gradle"; "properties"; "rst"; "tex"; "org"; "srt"; "vtt"; "license" ]
[@@ocamlformat "disable"]

let name_of (f : Api.file) =
  if f.original_name <> "" then f.original_name else f.short_name

let kind (f : Api.file) =
  let m = String.lowercase_ascii f.mime_type in
  let name = name_of f in
  let ext = Option.value (Mime.extension name) ~default:"" in
  let ext_mime = Option.value (Mime.of_filename name) ~default:"" in
  let has p = Util.starts_with ~prefix:p m || Util.starts_with ~prefix:p ext_mime in
  if m = "image/svg+xml" then Image
  else if has "image/" then Image
  else if has "video/" then Video
  else if has "audio/" then Audio
  else if
    has "text/" || List.mem m text_mimes || List.mem ext text_exts
    || Highlight.of_filename name <> None
  then Text
  else Other

(* ---------- Cache ---------- *)

let cache_dir () =
  let base =
    match Util.getenv "XDG_CACHE_HOME" with
    | Some d -> d
    | None -> Util.home () // ".cache"
  in
  base // "ossicli" // "previews"

let cache_path (f : Api.file) suffix =
  let safe = String.map (function '/' | '\\' | ':' -> '_' | c -> c) f.short_name in
  cache_dir () // Printf.sprintf "%s-%.0f%s" safe f.updated_at suffix

let ensure_cache () = Util.mkdir_p ~perm:0o700 (cache_dir ())

(* Remove cached previews older than a week. *)
let prune () =
  let dir = cache_dir () in
  let cutoff = Unix.gettimeofday () -. (7. *. 86400.) in
  match Sys.readdir dir with
  | exception Sys_error _ -> ()
  | entries ->
      Array.iter
        (fun e ->
          let p = dir // e in
          match Unix.stat p with
          | st when st.st_mtime < cutoff -> ( try Sys.remove p with Sys_error _ -> ())
          | _ -> ()
          | exception Unix.Unix_error _ -> ())
        entries

let fetch api (f : Api.file) suffix =
  let p = cache_path f suffix in
  if Sys.file_exists p then Ok p
  else
    let* () = ensure_cache () in
    let* () = Result.map_error Api.error_to_string (Api.download api f ~dest:p) in
    Ok p

(* At most [text_limit] bytes, cached. *)
let fetch_prefix api (f : Api.file) =
  let p = cache_path f ".txt" in
  match Util.read_file p with
  | Ok s -> Ok s
  | Error _ ->
      let* s =
        Result.map_error Api.error_to_string
          (Api.download_prefix api f ~max_bytes:text_limit)
      in
      let s = if String.length s > text_limit then String.sub s 0 text_limit else s in
      (match ensure_cache () with
      | Ok () -> ignore (Util.write_file_private p s)
      | Error _ -> ());
      Ok s

(* ---------- Text ---------- *)

let looks_binary s =
  let n = min (String.length s) 8192 in
  let rec go i = i < n && (s.[i] = '\000' || go (i + 1)) in
  go 0

let expand_tabs s =
  if not (String.contains s '\t') then s
  else
    let b = Buffer.create (String.length s + 16) in
    String.iter
      (fun c -> if c = '\t' then Buffer.add_string b "    " else Buffer.add_char b c)
      s;
    Buffer.contents b

(* Cut at the last complete line, so a truncated multi-byte character or
   half-line does not end the preview. *)
let trim_partial_line s =
  match String.rindex_opt s '\n' with Some i when i > 0 -> String.sub s 0 i | _ -> s

let load_text api (f : Api.file) =
  let* raw = fetch_prefix api f in
  if looks_binary raw then Ok (Unavailable "This looks like a binary file.")
  else
    let truncated = f.size > String.length raw || String.length raw >= text_limit in
    let raw = if truncated then trim_partial_line raw else raw in
    let lang = Highlight.of_filename (name_of f) in
    let lang =
      match (lang, f.mime_type) with
      | None, "application/json" -> Highlight.of_filename "x.json"
      | None, ("application/xml" | "text/html" | "image/svg+xml") ->
          Highlight.of_filename "x.xml"
      | l, _ -> l
    in
    let text = expand_tabs raw in
    let lines = Highlight.highlight lang text |> Array.of_list in
    Ok (Code { lang = Option.map Highlight.lang_name lang; lines; truncated })

(* ---------- Media (ffprobe / ffmpeg) ---------- *)

let have exe = Util.find_in_path exe <> None

let duration secs =
  let s = int_of_float secs in
  if s >= 3600 then Printf.sprintf "%d:%02d:%02d" (s / 3600) (s / 60 mod 60) (s mod 60)
  else Printf.sprintf "%d:%02d" (s / 60) (s mod 60)

let fps s =
  match String.split_on_char '/' s with
  | [ a; b ] -> (
      match (float_of_string_opt a, float_of_string_opt b) with
      | Some a, Some b when b > 0. -> Some (a /. b)
      | _ -> None)
  | _ -> float_of_string_opt s

let probe url =
  match
    Util.run_capture "ffprobe"
      [ "-v"; "error"; "-print_format"; "json"; "-show_format"; "-show_streams"; url ]
  with
  | Ok { status = Unix.WEXITED 0; stdout; _ } -> (
      match Yojson.Safe.from_string stdout with
      | exception Yojson.Json_error _ -> []
      | j ->
          let str k o =
            match Api.field k o with Some (`String s) -> Some s | _ -> None
          in
          let num k o =
            match Api.field k o with
            | Some (`Int i) -> Some (float_of_int i)
            | Some (`String s) -> float_of_string_opt s
            | _ -> None
          in
          let format = Option.value (Api.field "format" j) ~default:`Null in
          let streams =
            match Api.field "streams" j with Some (`List l) -> l | _ -> []
          in
          let rows = ref [] in
          let add k v = rows := (k, v) :: !rows in
          Option.iter (fun d -> add "Duration" (duration d)) (num "duration" format);
          Option.iter (add "Container") (str "format_long_name" format);
          List.iter
            (fun s ->
              let codec = Option.value (str "codec_name" s) ~default:"?" in
              match str "codec_type" s with
              | Some "video" ->
                  let dims =
                    match (num "width" s, num "height" s) with
                    | Some w, Some h -> Printf.sprintf " %.0f×%.0f" w h
                    | _ -> ""
                  in
                  let rate =
                    match Option.bind (str "avg_frame_rate" s) fps with
                    | Some r when r > 0. -> Printf.sprintf " @ %.4g fps" r
                    | _ -> ""
                  in
                  add "Video" (codec ^ dims ^ rate)
              | Some "audio" ->
                  let hz =
                    match num "sample_rate" s with
                    | Some r -> Printf.sprintf " %.4g kHz" (r /. 1000.)
                    | None -> ""
                  in
                  let ch =
                    match num "channels" s with
                    | Some 1. -> " mono"
                    | Some 2. -> " stereo"
                    | Some n -> Printf.sprintf " %.0f channels" n
                    | None -> ""
                  in
                  add "Audio" (codec ^ hz ^ ch)
              | _ -> ())
            streams;
          Option.iter
            (fun b -> add "Bitrate" (Printf.sprintf "%.0f kb/s" (b /. 1000.)))
            (num "bit_rate" format);
          List.rev !rows)
  | _ -> []

let thumbnail (f : Api.file) =
  let out = cache_path f "-thumb.png" in
  if Sys.file_exists out then Some out
  else
    match ensure_cache () with
    | Error _ -> None
    | Ok () ->
        let attempt seek =
          Util.run_capture "ffmpeg"
            [ "-nostdin"; "-v"; "error"; "-y"; "-ss"; seek; "-i"; f.url; "-frames:v"; "1";
              "-vf"; "scale='min(960,iw)':-2"; out ]
          [@ocamlformat "disable"]
        in
        let ok () = Sys.file_exists out && (Unix.stat out).st_size > 0 in
        (match attempt "1" with
        | Ok { status = Unix.WEXITED 0; _ } when ok () -> ()
        | _ -> ignore (attempt "0"));
        if ok () then Some out else None

let load_media (f : Api.file) ~video =
  let base = [ ("Type", f.mime_type); ("Size", Util.human_size f.size) ] in
  if not (have "ffprobe") then
    Ok
      (Media
         {
           info = base;
           thumb = None;
           note =
             Some
               "Terminals can't play audio or video. Install ffmpeg for media details \
                and video thumbnails; press o to open it in your browser.";
         })
  else
    let info = probe f.url in
    let thumb = if video && have "ffmpeg" then thumbnail f else None in
    Ok
      (Media
         {
           info =
             (if info = [] then base else info @ [ ("Size", Util.human_size f.size) ]);
           thumb;
           note = Some "Press o to play it in your browser.";
         })

(* ---------- Loading ---------- *)

let load api (f : Api.file) =
  match kind f with
  | Text -> load_text api f
  | Image ->
      if f.size > image_limit then
        Ok (Unavailable "This image is too large to preview here. Press o to open it.")
      else
        let* path =
          fetch api f
            (match Mime.extension (name_of f) with Some e -> "." ^ e | None -> "")
        in
        Ok (Picture { path })
  | Video -> load_media f ~video:true
  | Audio -> load_media f ~video:false
  | Other ->
      (* Unknown types are often text: sniff the beginning. *)
      if f.size <= 4 * text_limit then load_text api f
      else Ok (Unavailable "No preview available for this file type. Press o to open it.")

(* ---------- Images ---------- *)

type graphics = Kitty | Blocks

let graphics () =
  match Option.map String.lowercase_ascii (Util.getenv "OSSICLI_GRAPHICS") with
  | Some "kitty" -> Kitty
  | Some _ -> Blocks
  | None ->
      let env k = Option.value (Util.getenv k) ~default:"" in
      (* Multiplexers don't forward the graphics protocol by default. *)
      if env "TMUX" <> "" || env "STY" <> "" || env "ZELLIJ" <> "" then Blocks
      else if
        env "KITTY_WINDOW_ID" <> ""
        || List.mem (env "TERM") [ "xterm-kitty"; "xterm-ghostty" ]
        || List.mem (env "TERM_PROGRAM") [ "ghostty"; "WezTerm" ]
      then Kitty
      else Blocks

(* chafa probes the controlling terminal for its capabilities by default,
   which would steal the TUI's input; always turn that off. Versions older
   than the option don't probe, so retry without it if it is rejected. *)
let chafa args =
  let run args =
    match Util.run_capture "chafa" args with
    | Error `Not_found -> Error `Missing
    | Error (`Msg e) -> Error (`Failed e)
    | Ok { status = Unix.WEXITED 0; stdout; _ } -> Ok stdout
    | Ok { stderr; _ } ->
        Error (`Failed (match String.trim stderr with "" -> "chafa failed" | e -> e))
  in
  match run ("--probe" :: "off" :: args) with
  | Error (`Failed e) when Highlight.find_from e 0 "probe" <> None -> run args
  | r -> r

let chafa_hint = "Install chafa to preview images in this terminal (press o to open it)."

let blocks path ~w ~h =
  match
    chafa
      [ "--format"; "symbols"; "--size"; Printf.sprintf "%dx%d" w h; "--animate"; "off";
        "--polite"; "on"; path ]
    [@ocamlformat "disable"]
  with
  | Ok out -> Ok (Ansi.parse out)
  | Error `Missing -> Error chafa_hint
  | Error (`Failed e) -> Error ("Could not render the image: " ^ e)

type kitty = { id : int; transmit : string; cols : int; rows : int }

let png_size data =
  if String.length data >= 24 && String.sub data 0 8 = "\137PNG\r\n\026\n" then
    Some
      ( Int32.to_int (String.get_int32_be data 16),
        Int32.to_int (String.get_int32_be data 20) )
  else None

(* Fit an image into a [w]x[h] cell box keeping its aspect ratio, assuming
   cells are twice as tall as they are wide. *)
let fit ~w ~h (iw, ih) =
  let iw = max 1 iw and ih = max 1 ih in
  let max_cols = max 1 w and max_rows = max 1 h in
  let rows_for cols =
    max 1 (int_of_float (Float.round (float cols *. float ih /. (2. *. float iw))))
  in
  let cols_for rows =
    max 1 (int_of_float (Float.round (float rows *. 2. *. float iw /. float ih)))
  in
  let cols = max_cols in
  let rows = rows_for cols in
  if rows <= max_rows then (cols, rows) else (min max_cols (cols_for max_rows), max_rows)

let apc ctrl payload = Printf.sprintf "\027_G%s;%s\027\\" ctrl payload

let kitty_of_png ~id data ~w ~h =
  match png_size data with
  | None -> None
  | Some dims ->
      let cols, rows = fit ~w ~h dims in
      let b64 = Util.base64_encode data in
      let chunk = 4096 in
      let n = String.length b64 in
      let buf = Buffer.create (n + 256) in
      let rec go off first =
        if off < n then (
          let len = min chunk (n - off) in
          let more = if off + len < n then 1 else 0 in
          let ctrl =
            if first then
              Printf.sprintf "a=T,f=100,t=d,i=%d,p=1,q=2,C=1,c=%d,r=%d,m=%d" id cols rows
                more
            else Printf.sprintf "m=%d" more
          in
          Buffer.add_string buf (apc ctrl (String.sub b64 off len));
          go (off + len) false)
      in
      go 0 true;
      Some { id; transmit = Buffer.contents buf; cols; rows }

(* Reuse chafa's kitty output (it decodes every format), tagging the first
   command with our image id so the image can be re-placed and deleted. *)
let kitty_of_chafa ~id out =
  let apcs = ref [] in
  let n = String.length out in
  let rec scan i =
    match Highlight.find_from out i "\027_G" with
    | None -> ()
    | Some j -> (
        match Highlight.find_from out j "\027\\" with
        | None -> ()
        | Some k ->
            apcs := String.sub out j (k + 2 - j) :: !apcs;
            scan (k + 2))
  in
  if n > 0 then scan 0;
  match List.rev !apcs with
  | [] -> None
  | first :: rest ->
      let semi =
        match String.index_opt first ';' with
        | Some i -> i
        | None -> String.length first - 2
      in
      let ctrl = String.sub first 3 (semi - 3) in
      let param k =
        String.split_on_char ',' ctrl
        |> List.find_map (fun kv ->
            match String.split_on_char '=' kv with
            | [ k'; v ] when k' = k -> int_of_string_opt v
            | _ -> None)
      in
      let first =
        "\027_G"
        ^ Printf.sprintf "i=%d,p=1,q=2,C=1," id
        ^ String.sub first 3 (String.length first - 3)
      in
      Some
        {
          id;
          transmit = String.concat "" (first :: rest);
          cols = Option.value (param "c") ~default:0;
          rows = Option.value (param "r") ~default:0;
        }

(* PNGs go to the terminal as-is (compact); other formats are decoded by
   chafa, which sends raw pixels. *)
let kitty path ~id ~w ~h =
  let* data = Util.read_file path in
  match kitty_of_png ~id data ~w ~h with
  | Some k -> Ok k
  | None -> (
      match
        chafa
          [ "--format"; "kitty"; "--size"; Printf.sprintf "%dx%d" w h; "--animate"; "off";
            "--polite"; "on"; path ]
        [@ocamlformat "disable"]
      with
      | Ok out -> (
          match kitty_of_chafa ~id out with
          | Some k -> Ok k
          | None -> Error "chafa produced no image")
      | Error (`Failed e) -> Error ("Could not render the image: " ^ e)
      | Error `Missing ->
          Error "Install chafa to preview non-PNG images (press o to open it).")

let kitty_place k =
  let size =
    if k.cols > 0 && k.rows > 0 then Printf.sprintf ",c=%d,r=%d" k.cols k.rows else ""
  in
  Printf.sprintf "\027_Ga=p,i=%d,p=1,q=2,C=1%s\027\\" k.id size

let kitty_delete id = Printf.sprintf "\027_Ga=d,d=I,i=%d,q=2\027\\" id
let kitty_delete_all = "\027_Ga=d,d=A,q=2\027\\"
