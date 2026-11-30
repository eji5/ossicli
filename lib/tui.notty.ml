(* Interactive terminal UI built on notty.

   Network work runs on a background thread and posts closures back to the
   UI thread through a self-pipe, so the UI stays responsive (spinner,
   progress bar) while files upload. *)

open Notty
open Notty.Infix
module Term = Notty_unix.Term

let available = true

(* ---------- Line editor ---------- *)

module Edit = struct
  type t = { text : string; pos : int }

  let empty = { text = ""; pos = 0 }
  let of_string s = { text = s; pos = String.length s }
  let len t = String.length t.text
  let before t = String.sub t.text 0 t.pos
  let after t = String.sub t.text t.pos (len t - t.pos)
  let insert t s = { text = before t ^ s ^ after t; pos = t.pos + String.length s }

  let prev s i =
    let i = ref (i - 1) in
    while !i > 0 && Char.code s.[!i] land 0xC0 = 0x80 do
      decr i
    done;
    max 0 !i

  let next s i =
    let n = String.length s in
    let i = ref (i + 1) in
    while !i < n && Char.code s.[!i] land 0xC0 = 0x80 do
      incr i
    done;
    min n !i

  let backspace t =
    if t.pos = 0 then t
    else
      let p = prev t.text t.pos in
      { text = String.sub t.text 0 p ^ after t; pos = p }

  let delete t =
    if t.pos >= len t then t
    else
      let q = next t.text t.pos in
      { t with text = before t ^ String.sub t.text q (len t - q) }

  let delete_word t =
    let s = t.text and i = ref t.pos in
    let sep c = c = ' ' || c = '/' in
    while !i > 0 && sep s.[!i - 1] do
      decr i
    done;
    while !i > 0 && not (sep s.[!i - 1]) do
      decr i
    done;
    { text = String.sub s 0 !i ^ after t; pos = !i }

  let utf8 u =
    let b = Buffer.create 4 in
    Buffer.add_utf_8_uchar b u;
    Buffer.contents b

  (* [Some t'] if the key is an editing key. *)
  let key t (k : Unescape.key) =
    match k with
    | `ASCII c, ([] | [ `Shift ]) when c >= ' ' && c <> '\127' ->
        Some (insert t (String.make 1 c))
    | `Uchar u, _ -> Some (insert t (utf8 u))
    | `Backspace, _ | `ASCII 'H', [ `Ctrl ] -> Some (backspace t)
    | `Delete, _ | `ASCII 'D', [ `Ctrl ] -> Some (delete t)
    | `Arrow `Left, _ | `ASCII 'B', [ `Ctrl ] ->
        Some { t with pos = (if t.pos = 0 then 0 else prev t.text t.pos) }
    | `Arrow `Right, _ | `ASCII 'F', [ `Ctrl ] ->
        Some { t with pos = (if t.pos >= len t then t.pos else next t.text t.pos) }
    | `Home, _ | `ASCII 'A', [ `Ctrl ] -> Some { t with pos = 0 }
    | `End, _ | `ASCII 'E', [ `Ctrl ] -> Some { t with pos = len t }
    | `ASCII 'U', [ `Ctrl ] -> Some { text = after t; pos = 0 }
    | `ASCII 'K', [ `Ctrl ] -> Some { t with text = before t }
    | `ASCII 'W', [ `Ctrl ] -> Some (delete_word t)
    | _ -> None
end

(* ---------- Path completion ---------- *)

let common_prefix = function
  | [] -> ""
  | first :: rest ->
      List.fold_left
        (fun acc s ->
          let n = min (String.length acc) (String.length s) in
          let i = ref 0 in
          while !i < n && acc.[!i] = s.[!i] do
            incr i
          done;
          String.sub acc 0 !i)
        first rest

let complete_path input =
  if input = "~" then ("~/", [])
  else
    let expanded = Util.expand_tilde input in
    let dir, prefix =
      if input = "" then (".", "")
      else if Util.ends_with ~suffix:"/" expanded then (expanded, "")
      else (Filename.dirname expanded, Filename.basename expanded)
    in
    let entries = try Array.to_list (Sys.readdir dir) with Sys_error _ -> [] in
    let hidden = Util.starts_with ~prefix:"." prefix in
    let matches =
      entries
      |> List.filter (fun e ->
          Util.starts_with ~prefix e && (hidden || (e <> "" && e.[0] <> '.')))
      |> List.sort compare
    in
    match matches with
    | [] -> (input, [])
    | _ ->
        let typed_dir =
          match String.rindex_opt input '/' with
          | Some i -> String.sub input 0 (i + 1)
          | None -> ""
        in
        let completed = typed_dir ^ common_prefix matches in
        let is_dir name =
          try Sys.is_directory (Filename.concat dir name) with Sys_error _ -> false
        in
        let completed =
          match matches with [ m ] when is_dir m -> completed ^ "/" | _ -> completed
        in
        let shown = List.map (fun m -> if is_dir m then m ^ "/" else m) matches in
        (completed, if List.length matches > 1 then shown else [])

(* ---------- State ---------- *)

type sort = By_date | By_name | By_size | By_hits

let sort_label = function
  | By_date -> "newest"
  | By_name -> "name"
  | By_size -> "size"
  | By_hits -> "hits"

let next_sort = function
  | By_date -> By_name
  | By_name -> By_size
  | By_size -> By_hits
  | By_hits -> By_date

type prompt_kind = Upload | Replace of Api.file | Save of Api.file

type mode =
  | Browse
  | Filtering of Edit.t
  | Prompt of { kind : prompt_kind; edit : Edit.t; candidates : string list }
  | Confirm_delete of Api.file
  | Details of Api.file
  | Help
  | Previewing

type status = Info of string | Success of string | Failure of string
type preview_state = P_loading | P_ready of Preview.content | P_failed of string

type render_state =
  | R_loading
  | R_blocks of Ansi.line list
  | R_kitty of Preview.kitty
  | R_failed of string

type st = {
  api : Api.t;
  term : Term.t;
  wake_r : Unix.file_descr;
  wake_w : Unix.file_descr;
  mutex : Mutex.t;
  queue : (unit -> unit) Queue.t;
  mutable files : Api.file list;
  mutable view : Api.file array;
  mutable filter : string;
  mutable sort : sort;
  mutable sel : int;
  mutable top : int;
  mutable list_h : int;
  mutable mode : mode;
  mutable user : Api.user option;
  mutable status : status option;
  mutable busy : (string * float option) option;
  mutable spin : int;
  mutable loaded : bool;
  mutable quit : bool;
  mutable paste : Buffer.t option;
  graphics : Preview.graphics;
  previews : (string, preview_state) Hashtbl.t;
  renders : (string * int * int, render_state) Hashtbl.t;
  mutable pscroll : int;
  mutable bg_jobs : int;
  mutable kitty_pending : (Preview.kitty * int * int) option;
  mutable kitty_shown : int option;
  mutable kitty_sent : int list;
}

let selected st =
  if st.sel >= 0 && st.sel < Array.length st.view then Some st.view.(st.sel) else None

let rebuild ?select st =
  let keep =
    match select with
    | Some sn -> Some sn
    | None -> Option.map (fun (f : Api.file) -> f.short_name) (selected st)
  in
  let files = List.filter (Api.matches st.filter) st.files in
  let cmp (a : Api.file) (b : Api.file) =
    match st.sort with
    | By_date -> compare b.updated_at a.updated_at
    | By_name ->
        compare
          (String.lowercase_ascii a.original_name)
          (String.lowercase_ascii b.original_name)
    | By_size -> compare b.size a.size
    | By_hits -> compare b.hits a.hits
  in
  st.view <- Array.of_list (List.stable_sort cmp files);
  let n = Array.length st.view in
  (match keep with
  | Some sn -> (
      let rec find i =
        if i >= n then None
        else if st.view.(i).short_name = sn then Some i
        else find (i + 1)
      in
      match find 0 with Some i -> st.sel <- i | None -> ())
  | None -> ());
  st.sel <- max 0 (min st.sel (n - 1))

let move st delta =
  let n = Array.length st.view in
  if n > 0 then st.sel <- max 0 (min (n - 1) (st.sel + delta))

let set_status st s = st.status <- Some s

(* ---------- Background work ---------- *)

let post st f =
  Mutex.lock st.mutex;
  Queue.push f st.queue;
  Mutex.unlock st.mutex;
  try ignore (Unix.write_substring st.wake_w "!" 0 1) with Unix.Unix_error _ -> ()

let drain st =
  let buf = Bytes.create 256 in
  (try
     while Unix.read st.wake_r buf 0 256 > 0 do
       ()
     done
   with Unix.Unix_error _ -> ());
  Mutex.lock st.mutex;
  let jobs = Queue.fold (fun acc f -> f :: acc) [] st.queue |> List.rev in
  Queue.clear st.queue;
  Mutex.unlock st.mutex;
  List.iter (fun f -> f ()) jobs

type reporter = { progress : float -> unit; label : string -> unit }

let spawn st label work k =
  if st.busy <> None then set_status st (Info "Still working on the previous action...")
  else (
    st.busy <- Some (label, None);
    st.status <- None;
    let report =
      {
        progress =
          (fun p ->
            post st (fun () ->
                match st.busy with
                | Some (l, _) -> st.busy <- Some (l, Some p)
                | None -> ()));
        label = (fun l -> post st (fun () -> st.busy <- Some (l, None)));
      }
    in
    ignore
      (Thread.create
         (fun () ->
           let r =
             try work report with e -> Error (Api.Network (Printexc.to_string e))
           in
           post st (fun () ->
               st.busy <- None;
               k r))
         ()))

let fail st e = set_status st (Failure (Api.error_to_string e))

(* Background work that does not block other actions (preview loading). *)
let spawn_bg st work k =
  st.bg_jobs <- st.bg_jobs + 1;
  ignore
    (Thread.create
       (fun () ->
         let r = try work () with e -> Error (Printexc.to_string e) in
         post st (fun () ->
             st.bg_jobs <- st.bg_jobs - 1;
             k r))
       ())

let preview_key (f : Api.file) = Printf.sprintf "%s@%.0f" f.short_name f.updated_at

let preview_of st (f : Api.file) =
  let key = preview_key f in
  match Hashtbl.find_opt st.previews key with
  | Some p -> p
  | None ->
      Hashtbl.replace st.previews key P_loading;
      spawn_bg st
        (fun () -> Preview.load st.api f)
        (fun r ->
          Hashtbl.replace st.previews key
            (match r with Ok c -> P_ready c | Error e -> P_failed e));
      P_loading

let image_render st path ~w ~h =
  let key = (path, w, h) in
  match Hashtbl.find_opt st.renders key with
  | Some r -> r
  | None ->
      Hashtbl.replace st.renders key R_loading;
      let id = (Hashtbl.hash key land 0xFFFFFF) + 1 in
      let graphics = st.graphics in
      spawn_bg st
        (fun () ->
          match graphics with
          | Preview.Kitty ->
              Result.map (fun k -> R_kitty k) (Preview.kitty path ~id ~w ~h)
          | Preview.Blocks -> Result.map (fun l -> R_blocks l) (Preview.blocks path ~w ~h))
        (fun r ->
          Hashtbl.replace st.renders key
            (match r with Ok x -> x | Error e -> R_failed e));
      R_loading

let refresh ?select st =
  spawn st "Loading files"
    (fun _ ->
      Result.bind (Api.me st.api) (fun user ->
          Result.map (fun files -> (user, files)) (Api.list_files st.api)))
    (function
      | Ok (user, files) ->
          st.user <- Some user;
          st.files <- files;
          st.loaded <- true;
          rebuild ?select st
      | Error e ->
          st.loaded <- true;
          fail st e)

let copy_url st (f : Api.file) =
  match Util.copy_to_clipboard f.url with
  | Ok _ -> set_status st (Success ("Copied " ^ f.url))
  | Error e -> set_status st (Failure ("Could not copy to clipboard: " ^ e))

let open_url st (f : Api.file) =
  match Util.open_url f.url with
  | Ok () -> set_status st (Info ("Opened " ^ f.url))
  | Error e -> set_status st (Failure ("Could not open a browser: " ^ e))

let upload st paths =
  let missing = List.filter (fun p -> not (Sys.file_exists p)) paths in
  let dirs = List.filter (fun p -> Sys.file_exists p && Sys.is_directory p) paths in
  match (paths, missing, dirs) with
  | [], _, _ -> set_status st (Failure "No file given.")
  | _, m :: _, _ -> set_status st (Failure (Printf.sprintf "No such file: %s" m))
  | _, [], d :: _ -> set_status st (Failure (Printf.sprintf "%s is a directory." d))
  | _ ->
      let total = List.length paths in
      spawn st "Uploading"
        (fun report ->
          let rec go i acc = function
            | [] -> Ok (List.rev acc)
            | p :: rest -> (
                report.label
                  (if total = 1 then "Uploading " ^ Util.basename p
                   else Printf.sprintf "Uploading %s (%d/%d)" (Util.basename p) i total);
                match Api.upload ~progress:report.progress st.api p with
                | Ok f -> go (i + 1) (f :: acc) rest
                | Error e -> if acc = [] then Error e else Ok (List.rev acc))
          in
          go 1 [] paths)
        (function
          | Error e -> fail st e
          | Ok uploaded ->
              st.files <- uploaded @ st.files;
              let first = List.hd uploaded in
              rebuild ~select:first.short_name st;
              let urls =
                String.concat "\n" (List.map (fun (f : Api.file) -> f.url) uploaded)
              in
              let copied =
                match Util.copy_to_clipboard urls with
                | Ok _ -> " (copied to clipboard)"
                | Error _ -> ""
              in
              let n = List.length uploaded in
              if n < total then
                set_status st
                  (Failure
                     (Printf.sprintf "Uploaded %d of %d files; the rest failed." n total))
              else if n = 1 then
                set_status st (Success ("Uploaded → " ^ first.url ^ copied))
              else set_status st (Success (Printf.sprintf "Uploaded %d files%s" n copied)))

let replace st (f : Api.file) path =
  if not (Sys.file_exists path) then set_status st (Failure ("No such file: " ^ path))
  else
    spawn st ("Replacing " ^ f.short_name)
      (fun r -> Api.replace ~progress:r.progress st.api f.short_name path)
      (function
        | Error e -> fail st e
        | Ok nf ->
            st.files <-
              List.map
                (fun (x : Api.file) -> if x.short_name = f.short_name then nf else x)
                st.files;
            rebuild ~select:nf.short_name st;
            set_status st (Success ("Replaced " ^ nf.short_name)))

let save st (f : Api.file) dest =
  let dest = Util.expand_tilde (String.trim dest) in
  let dest =
    if Sys.file_exists dest && Sys.is_directory dest then
      Filename.concat dest (Util.basename f.original_name)
    else dest
  in
  if dest = "" then set_status st (Failure "No destination given.")
  else if Sys.file_exists dest then
    set_status st (Failure (dest ^ " already exists; choose another name."))
  else
    spawn st
      ("Downloading " ^ f.short_name)
      (fun r -> Api.download ~progress:r.progress st.api f ~dest)
      (function
        | Error e -> fail st e | Ok () -> set_status st (Success ("Saved to " ^ dest)))

let delete st (f : Api.file) =
  spawn st ("Deleting " ^ f.short_name)
    (fun _ -> Api.delete st.api f.short_name)
    (function
      | Error e -> fail st e
      | Ok () ->
          st.files <-
            List.filter (fun (x : Api.file) -> x.short_name <> f.short_name) st.files;
          rebuild st;
          set_status st (Success ("Deleted " ^ f.short_name)))

(* ---------- Drawing ---------- *)

let accent = A.(fg (rgb ~r:5 ~g:3 ~b:0))
let dim = A.(fg (gray 12))
let bar = A.(bg (gray 3) ++ fg (gray 20))
let sel_attr = A.(bg (rgb ~r:0 ~g:1 ~b:3) ++ fg white)
let border = A.(fg (gray 10))
let txt attr s = I.string attr (Util.sanitize s)

(* Exactly [w] cells wide: truncated with an ellipsis, or padded. *)
let fit ?(right = false) attr w s =
  if w <= 0 then I.empty
  else
    let img = txt attr s in
    let iw = I.width img in
    if iw = w then img
    else if iw < w then
      let pad = I.char attr ' ' (w - iw) 1 in
      if right then pad <|> img else img <|> pad
    else if w = 1 then I.string attr "…"
    else I.hcrop 0 (iw - (w - 1)) img <|> I.string attr "…"

let spinner = [| "⠋"; "⠙"; "⠹"; "⠸"; "⠼"; "⠴"; "⠦"; "⠧"; "⠇"; "⠏" |]

type columns = { short : int; size : int; hits : int; date : int; name : int }

let columns w =
  let short = if w >= 44 then 14 else 0 in
  let size = 9 in
  let hits = if w >= 64 then 6 else 0 in
  let date = if w >= 54 then 12 else 0 in
  let gaps =
    2
    + (if short > 0 then 2 else 0)
    + 1
    + (if hits > 0 then 1 else 0)
    + if date > 0 then 2 else 0
  in
  { short; size; hits; date; name = max 4 (w - short - size - hits - date - gaps) }

let row cols attr ~marker name short size hits date =
  let gap n = I.char attr ' ' n 1 in
  let cell w ?right s = if w > 0 then fit ?right attr w s else I.empty in
  I.hcat
    [
      fit attr 2 marker;
      cell cols.name name;
      (if cols.short > 0 then gap 2 else I.empty);
      cell cols.short short;
      gap 1;
      cell ~right:true cols.size size;
      (if cols.hits > 0 then gap 1 else I.empty);
      cell ~right:true cols.hits hits;
      (if cols.date > 0 then gap 2 else I.empty);
      cell cols.date date;
    ]

let file_row cols ~selected:is_sel (f : Api.file) =
  let attr = if is_sel then sel_attr else A.empty in
  let name = if f.original_name = "" then f.short_name else f.original_name in
  row cols attr
    ~marker:(if is_sel then "▌" else " ")
    name f.short_name (Util.human_size f.size) (string_of_int f.hits)
    (Util.relative_time_of_ms f.updated_at)

let header_row st cols =
  let mark s by = if st.sort = by then s ^ " ▾" else s in
  row cols
    A.(dim ++ st bold)
    ~marker:" " (mark "NAME" By_name) "SHORT NAME" (mark "SIZE" By_size)
    (mark "HITS" By_hits) (mark "UPDATED" By_date)

let title_bar st w =
  let left =
    I.string A.(accent ++ st bold) " ossicli " <|> I.string bar " doggo.ninja "
  in
  let right =
    match st.user with
    | None -> ""
    | Some u ->
        Printf.sprintf "%s · %s used · %s · %d files " u.name (Util.human_size u.usage)
          u.preferred_domain (List.length st.files)
  in
  let rw = max 0 (w - I.width left) in
  I.hsnap ~align:`Left w (left <|> fit ~right:true bar rw right) </> I.char bar ' ' w 1

let key_hints st =
  match st.mode with
  | Browse ->
      "↑↓ move  ⏎ details  p preview  u upload  c copy  o open  w save  d delete  / \
       filter  s sort  r refresh  ? help  q quit"
  | Filtering _ -> "type to filter  ⏎ keep  esc clear"
  | Prompt _ -> "⏎ confirm  tab complete  esc cancel  (tip: drag files into the terminal)"
  | Confirm_delete _ -> "y delete  n cancel"
  | Details _ -> "c copy  o open  w save  R replace  d delete  esc close"
  | Help -> "esc close"
  | Previewing -> "←→ prev/next file  ↑↓ scroll  c copy  o open  w save  esc close"

let progress_bar w pct =
  let filled = int_of_float (float_of_int w *. pct /. 100.) in
  let filled = max 0 (min w filled) in
  I.uchar accent (Uchar.of_int 0x2588) filled 1
  <|> I.uchar dim (Uchar.of_int 0x2591) (w - filled) 1

let prompt_label = function
  | Upload -> "Upload: "
  | Replace f -> Printf.sprintf "Replace %s with: " f.short_name
  | Save _ -> "Save to: "

(* A single-line text field that scrolls horizontally so the cursor stays
   visible. Returns the image and the cursor column. *)
let edit_view ~label ~w (edit : Edit.t) =
  let before = txt A.empty (Edit.before edit) and after = txt A.empty (Edit.after edit) in
  let avail = max 2 (w - I.width label - 1) in
  let bw = I.width before in
  let before, bw =
    if bw >= avail then
      let keep = avail - 1 in
      (I.string dim "…" <|> I.hcrop (bw - keep) 0 before, avail)
    else (before, bw)
  in
  (label <|> before <|> after, I.width label + bw)

(* Returns the status-line image and an optional cursor column. *)
let status_line st w =
  match (st.busy, st.mode) with
  | Some (label, pct), _ ->
      let head = I.string accent (spinner.(st.spin mod Array.length spinner) ^ " ") in
      let label = txt A.empty label in
      let img =
        match pct with
        | None -> head <|> label <|> I.string dim "..."
        | Some p ->
            let bw = max 0 (min 30 (w - I.width head - I.width label - 8)) in
            head <|> label <|> I.string A.empty "  " <|> progress_bar bw p
            <|> I.string A.empty (Printf.sprintf " %3.0f%%" p)
      in
      (img, None)
  | None, Prompt { kind; edit; _ } ->
      let label = I.string A.(accent ++ st bold) (prompt_label kind) in
      let img, cx = edit_view ~label ~w edit in
      (img, Some cx)
  | None, Filtering edit ->
      let label = I.string A.(accent ++ st bold) "Filter: " in
      let img, cx = edit_view ~label ~w edit in
      ( img
        <|> I.string dim
              (Printf.sprintf "   %d of %d" (Array.length st.view) (List.length st.files)),
        Some cx )
  | None, _ -> (
      match st.status with
      | Some (Info s) -> (txt A.empty s, None)
      | Some (Success s) -> (txt A.(fg green) ("✓ " ^ s), None)
      | Some (Failure s) -> (txt A.(fg red ++ st bold) ("✗ " ^ s), None)
      | None ->
          if st.filter <> "" then
            ( txt dim
                (Printf.sprintf "Filter “%s”: %d of %d files (/ to edit, esc to clear)"
                   st.filter (Array.length st.view) (List.length st.files)),
              None )
          else (I.empty, None))

let detail_line st w =
  match st.mode with
  | Prompt { candidates = _ :: _ as cs; _ } -> fit dim w (String.concat "  " cs)
  | _ -> (
      match selected st with
      | None -> I.empty
      | Some f ->
          fit dim w
            (Printf.sprintf "%s  ·  %s  ·  %s" f.url
               (if f.mime_type = "" then "unknown type" else f.mime_type)
               (Util.local_date_of_ms f.updated_at)))

let frame ~title content =
  let cw = I.width content and ch = I.height content in
  let iw = cw + 4 in
  let line n = I.uchar border (Uchar.of_int 0x2500) n 1 in
  let corner c = I.uchar border (Uchar.of_int c) 1 1 in
  let vbar = I.uchar border (Uchar.of_int 0x2502) 1 (ch + 2) in
  let title = I.string A.(accent ++ st bold) (" " ^ title ^ " ") in
  let top =
    corner 0x256d
    <|> (I.hcrop 0 (max 0 (I.width title + 1 - iw)) (I.hpad 1 0 title) </> line iw)
    <|> corner 0x256e
  in
  let bottom = corner 0x2570 <|> line iw <|> corner 0x256f in
  let body = I.pad ~l:2 ~t:1 content </> I.char A.empty ' ' iw (ch + 2) in
  top <-> (vbar <|> body <|> vbar) <-> bottom

let kv rows =
  let kw = List.fold_left (fun m (k, _) -> max m (String.length k)) 0 rows in
  I.vcat (List.map (fun (k, v) -> fit dim (kw + 2) k <|> txt A.empty v) rows)

let help_box () =
  frame ~title:"Keys"
    (kv
       [
         ("↑ ↓ / j k", "move selection");
         ("PgUp PgDn", "move one page");
         ("g / G", "first / last file");
         ("⏎ / i", "file details");
         ("p / space", "preview: images, highlighted text, media info");
         ("u", "upload a file (or drag files into the terminal)");
         ("c / y", "copy the URL to the clipboard");
         ("o", "open in the browser");
         ("w", "save (download) to disk");
         ("R", "replace contents, keeping the URL");
         ("d", "delete (asks for confirmation)");
         ("/", "filter by name");
         ("s", "cycle sort: newest, name, size, hits");
         ("r", "refresh");
         ("q / Ctrl-C", "quit");
       ])

let details_box (f : Api.file) =
  frame ~title:"File"
    (kv
       [
         ("Name", f.original_name);
         ("Short name", f.short_name);
         ("URL", f.url);
         ("Type", f.mime_type);
         ("Size", Printf.sprintf "%s (%d bytes)" (Util.human_size f.size) f.size);
         ("Hits", string_of_int f.hits);
         ("Updated", Util.local_date_of_ms f.updated_at);
       ])

let confirm_box (f : Api.file) =
  frame ~title:"Delete file?"
    (I.vcat
       [
         txt A.(st bold) (if f.original_name = "" then f.short_name else f.original_name);
         txt dim f.url;
         I.void 1 1;
         txt A.(fg red) "This permanently deletes the file and breaks its URL.";
         I.void 1 1;
         I.string A.(st bold) "y"
         <|> I.string A.empty " delete    "
         <|> I.string A.(st bold) "n"
         <|> I.string A.empty " cancel";
       ])

let center w h img = I.hsnap w (I.vsnap h img)

(* ---------- Preview rendering ---------- *)

let code_attr = function
  | Highlight.Plain -> A.empty
  | Keyword -> A.(fg lightmagenta)
  | Type -> A.(fg lightcyan)
  | String -> A.(fg green)
  | Number -> A.(fg (rgb ~r:5 ~g:3 ~b:0))
  | Comment -> A.(fg (gray 11) ++ st italic)
  | Heading -> A.(fg (rgb ~r:5 ~g:3 ~b:0) ++ st bold)
  | Added -> A.(fg green)
  | Removed -> A.(fg red)
  | Meta -> A.(fg lightblue)

let base16 =
  A.[| black; red; green; yellow; blue; magenta; cyan; white; lightblack; lightred;
       lightgreen; lightyellow; lightblue; lightmagenta; lightcyan; lightwhite |]
[@@ocamlformat "disable"]

let color_of = function
  | Ansi.Rgb (r, g, b) ->
      let c x = max 0 (min 255 x) in
      A.rgb_888 ~r:(c r) ~g:(c g) ~b:(c b)
  | Ansi.Index n when n >= 0 && n < 16 -> base16.(n)
  | Ansi.Index n when n >= 16 && n < 232 ->
      let n = n - 16 in
      A.rgb ~r:(n / 36) ~g:(n / 6 mod 6) ~b:(n mod 6)
  | Ansi.Index n -> A.gray (max 0 (min 23 (n - 232)))

let ansi_attr (s : Ansi.style) =
  let a = match s.fg with Some c -> A.fg (color_of c) | None -> A.empty in
  let a = match s.bg with Some c -> A.(a ++ bg (color_of c)) | None -> a in
  let a = if s.bold then A.(a ++ st bold) else a in
  if s.reverse then A.(a ++ st reverse) else a

let spin_text st label = spinner.(st.spin mod Array.length spinner) ^ " " ^ label

(* An image inside the box at (x, y), [w] x [h] cells. With the kitty
   protocol the cells stay blank and the image is placed after the frame. *)
let image_area st path ~x ~y ~w ~h =
  if w < 4 || h < 2 then I.empty
  else
    match image_render st path ~w ~h with
    | R_loading -> center w h (txt dim (spin_text st "Rendering..."))
    | R_failed e -> center w h (txt dim e)
    | R_blocks lines ->
        let img =
          I.vcat
            (List.map
               (fun l -> I.hcat (List.map (fun (s, t) -> txt (ansi_attr s) t) l))
               lines)
        in
        center w h img
    | R_kitty k ->
        let cols = if k.cols > 0 then min k.cols w else w in
        let rows = if k.rows > 0 then min k.rows h else h in
        st.kitty_pending <- Some (k, x + ((w - cols) / 2), y + ((h - rows) / 2));
        I.char A.empty ' ' w h

let code_view st ~w ~h (lines : Highlight.span list array) =
  let n = Array.length lines in
  let gw = String.length (string_of_int n) in
  st.pscroll <- max 0 (min st.pscroll (max 0 (n - h)));
  I.vcat
    (List.init
       (max 0 (min h (n - st.pscroll)))
       (fun i ->
         let idx = st.pscroll + i in
         let gutter = I.string dim (Printf.sprintf "%*d  " gw (idx + 1)) in
         let body = I.hcat (List.map (fun (k, t) -> txt (code_attr k) t) lines.(idx)) in
         let line = gutter <|> body in
         I.hcrop 0 (max 0 (I.width line - w)) line))
  |> I.vsnap ~align:`Top h

let preview_header st w (f : Api.file) =
  let extra =
    match Hashtbl.find_opt st.previews (preview_key f) with
    | Some (P_ready (Preview.Code { lang; truncated; _ })) ->
        (match lang with Some l -> "  ·  " ^ l | None -> "")
        ^ if truncated then "  ·  first 256 KiB" else ""
    | _ -> ""
  in
  let name = if f.original_name = "" then f.short_name else f.original_name in
  fit
    A.(st bold)
    w
    (Printf.sprintf " %s  ·  %s  ·  %s%s  ·  %d/%d" name
       (if f.mime_type = "" then "unknown type" else f.mime_type)
       (Util.human_size f.size) extra (st.sel + 1) (Array.length st.view))

let preview_body st ~y ~w ~h (f : Api.file) =
  match preview_of st f with
  | P_loading -> center w h (txt dim (spin_text st "Loading preview..."))
  | P_failed e -> center w h (txt A.(fg red) ("Could not load the preview: " ^ e))
  | P_ready (Preview.Code { lines; _ }) -> code_view st ~w ~h lines
  | P_ready (Picture { path }) -> image_area st path ~x:0 ~y ~w ~h
  | P_ready (Unavailable msg) -> center w h (txt dim msg)
  | P_ready (Media { info; thumb; note }) -> (
      let rows =
        List.map (fun (k, v) -> fit dim 12 k <|> txt A.empty v) info
        @ match note with Some n -> [ I.void 1 1; txt dim n ] | None -> []
      in
      let top = I.pad ~l:2 ~t:1 ~b:1 (I.vcat rows) in
      let th = I.height top in
      match thumb with
      | Some p when h - th >= 4 ->
          I.vsnap ~align:`Top h (top <-> image_area st p ~x:0 ~y:(y + th) ~w ~h:(h - th))
      | _ -> I.vsnap ~align:`Top h top)

let render st (w, h) =
  if w < 30 || h < 8 then (I.string A.empty "Terminal too small", None)
  else
    let cols = columns w in
    let list_h = h - 5 in
    st.list_h <- list_h;
    let n = Array.length st.view in
    if st.sel < st.top then st.top <- st.sel
    else if st.sel >= st.top + list_h then st.top <- st.sel - list_h + 1;
    st.top <- max 0 (min st.top (max 0 (n - list_h)));
    let body =
      if n = 0 then
        let msg =
          if not st.loaded then "Loading..."
          else if st.files = [] then
            "No files yet. Press u to upload, or drag a file into this window."
          else Printf.sprintf "No files match “%s”." st.filter
        in
        center w list_h (txt dim msg)
      else
        I.vcat
          (List.init
             (min list_h (n - st.top))
             (fun i ->
               let idx = st.top + i in
               file_row cols ~selected:(idx = st.sel) st.view.(idx)))
        |> I.vsnap ~align:`Top list_h
    in
    st.kitty_pending <- None;
    let header, body =
      match (st.mode, selected st) with
      | Previewing, Some f -> (preview_header st w f, preview_body st ~y:2 ~w ~h:list_h f)
      | _ -> (header_row st cols, body)
    in
    let status, cx = status_line st w in
    let base =
      I.vcat
        [
          title_bar st w;
          header;
          body;
          detail_line st w;
          I.hsnap ~align:`Left w status;
          fit dim w (key_hints st);
        ]
    in
    let overlay =
      match st.mode with
      | Help -> Some (help_box ())
      | Details f -> Some (details_box f)
      | Confirm_delete f -> Some (confirm_box f)
      | _ -> None
    in
    let img = match overlay with Some o -> center w h o </> base | None -> base in
    (img, Option.map (fun x -> (min (w - 1) x, h - 2)) cx)

(* ---------- Input ---------- *)

let start_prompt ?(text = "") st kind =
  st.mode <- Prompt { kind; edit = Edit.of_string text; candidates = [] }

let run_prompt st kind text =
  st.mode <- Browse;
  match kind with
  | Upload -> upload st (Util.parse_paths text)
  | Replace f -> (
      match Util.parse_paths text with
      | [ p ] -> replace st f p
      | [] -> set_status st (Failure "No file given.")
      | _ -> set_status st (Failure "Replace takes a single file."))
  | Save f -> save st f text

let file_action st (f : Api.file) = function
  | 'c' | 'y' -> copy_url st f; true
  | 'o' -> open_url st f; true
  | 'w' -> start_prompt st (Save f) ~text:("./" ^ Util.basename f.original_name); true
  | 'R' -> start_prompt st (Replace f); true
  | 'd' -> st.mode <- Confirm_delete f; true
  | _ -> false
[@@ocamlformat "disable"]

let browse_key st (k : Unescape.key) =
  let page = max 1 (st.list_h - 1) in
  match k with
  | `ASCII 'C', [ `Ctrl ] | `ASCII 'q', [] -> st.quit <- true
  | (`Arrow `Up | `ASCII 'k'), _ | `ASCII 'P', [ `Ctrl ] -> move st (-1)
  | (`Arrow `Down | `ASCII 'j'), _ | `ASCII 'N', [ `Ctrl ] -> move st 1
  | `Page `Up, _ -> move st (-page)
  | `Page `Down, _ -> move st page
  | (`Home | `ASCII 'g'), _ -> st.sel <- 0
  | (`End | `ASCII 'G'), _ -> st.sel <- max 0 (Array.length st.view - 1)
  | (`Enter | `ASCII 'i'), _ -> Option.iter (fun f -> st.mode <- Details f) (selected st)
  | `ASCII ('u' | 'a'), [] -> start_prompt st Upload
  | `ASCII '/', [] -> st.mode <- Filtering (Edit.of_string st.filter)
  | `ASCII 's', [] ->
      st.sort <- next_sort st.sort;
      rebuild st;
      st.sel <- 0;
      set_status st (Info ("Sorted by " ^ sort_label st.sort))
  | `ASCII 'r', [] | `Function 5, _ -> refresh st
  | `ASCII '?', _ -> st.mode <- Help
  | `ASCII ('p' | ' '), [] ->
      if selected st <> None then (
        st.pscroll <- 0;
        st.mode <- Previewing)
  | `Escape, _ ->
      if st.filter <> "" then (
        st.filter <- "";
        rebuild st)
      else st.status <- None
  | `Delete, _ -> Option.iter (fun f -> st.mode <- Confirm_delete f) (selected st)
  | `ASCII c, [] -> (
      match selected st with Some f -> ignore (file_action st f c) | None -> ())
  | _ -> ()

let preview_key_event st (k : Unescape.key) =
  let page = max 1 (st.list_h - 2) in
  let step d =
    move st d;
    st.pscroll <- 0
  in
  match k with
  | `ASCII 'C', [ `Ctrl ] -> st.quit <- true
  | (`Escape | `ASCII ('q' | 'p' | ' ')), _ -> st.mode <- Browse
  | (`Arrow `Down | `ASCII 'j'), _ -> st.pscroll <- st.pscroll + 1
  | (`Arrow `Up | `ASCII 'k'), _ -> st.pscroll <- max 0 (st.pscroll - 1)
  | `Page `Down, _ -> st.pscroll <- st.pscroll + page
  | `Page `Up, _ -> st.pscroll <- max 0 (st.pscroll - page)
  | (`Home | `ASCII 'g'), _ -> st.pscroll <- 0
  | (`End | `ASCII 'G'), _ -> st.pscroll <- max_int / 2
  | (`Arrow `Right | `ASCII ('l' | 'n')), _ -> step 1
  | (`Arrow `Left | `ASCII ('h' | 'N')), _ -> step (-1)
  | `ASCII c, [] -> (
      match selected st with Some f -> ignore (file_action st f c) | None -> ())
  | _ -> ()

let handle_key st (k : Unescape.key) =
  match st.mode with
  | Browse -> browse_key st k
  | Previewing -> preview_key_event st k
  | Help -> st.mode <- Browse
  | Details f -> (
      match k with `ASCII c, [] when file_action st f c -> () | _ -> st.mode <- Browse)
  | Confirm_delete f -> (
      st.mode <- Browse;
      match k with
      | `ASCII ('y' | 'Y'), _ -> delete st f
      | _ -> set_status st (Info "Delete cancelled."))
  | Filtering edit -> (
      match k with
      | `Enter, _ -> st.mode <- Browse
      | `Escape, _ | `ASCII 'C', [ `Ctrl ] ->
          st.filter <- "";
          st.mode <- Browse;
          rebuild st
      | `Arrow `Up, _ -> move st (-1)
      | `Arrow `Down, _ -> move st 1
      | _ -> (
          match Edit.key edit k with
          | Some e ->
              st.mode <- Filtering e;
              st.filter <- e.text;
              st.sel <- 0;
              rebuild st
          | None -> ()))
  | Prompt { kind; edit; _ } -> (
      match k with
      | `Enter, _ -> run_prompt st kind edit.text
      | `Escape, _ | `ASCII 'C', [ `Ctrl ] -> st.mode <- Browse
      | `Tab, _ ->
          let completed, candidates = complete_path edit.text in
          st.mode <- Prompt { kind; edit = Edit.of_string completed; candidates }
      | _ -> (
          match Edit.key edit k with
          | Some e -> st.mode <- Prompt { kind; edit = e; candidates = [] }
          | None -> ()))

let paste_char (k : Unescape.key) =
  match k with
  | `ASCII c, _ -> Some (String.make 1 c)
  | `Uchar u, _ -> Some (Edit.utf8 u)
  | `Enter, _ -> Some "\n"
  | `Tab, _ -> Some " "
  | _ -> None

let finish_paste st text =
  (* Newlines separate dropped files in some terminals. *)
  let text = String.map (function '\n' | '\r' -> ' ' | c -> c) text |> String.trim in
  match st.mode with
  | Prompt { kind; edit; _ } ->
      st.mode <- Prompt { kind; edit = Edit.insert edit text; candidates = [] }
  | Filtering edit ->
      let e = Edit.insert edit text in
      st.mode <- Filtering e;
      st.filter <- e.text;
      rebuild st
  | Browse when text <> "" -> start_prompt st Upload ~text
  | _ -> ()

let handle_event st = function
  | `End -> st.quit <- true
  | `Resize _ -> ()
  | `Paste `Start -> st.paste <- Some (Buffer.create 256)
  | `Paste `End ->
      let text = match st.paste with Some b -> Buffer.contents b | None -> "" in
      st.paste <- None;
      finish_paste st text
  | `Key k -> (
      match st.paste with
      | Some b -> Option.iter (Buffer.add_string b) (paste_char k)
      | None -> handle_key st k)
  | `Mouse (`Press (`Scroll dir), _, _) when st.mode = Browse ->
      move st (if dir = `Up then -3 else 3)
  | `Mouse (`Press (`Scroll dir), _, _) when st.mode = Previewing ->
      st.pscroll <- max 0 (st.pscroll + if dir = `Up then -3 else 3)
  | `Mouse (`Press `Left, (_, y), _) when st.mode = Browse ->
      let idx = st.top + (y - 2) in
      if y >= 2 && y < 2 + st.list_h && idx < Array.length st.view then st.sel <- idx
  | `Mouse _ -> ()

(* Keep kitty-protocol images in step with the frame: delete what is no
   longer shown, transmit new images once, and re-place the current one
   after every frame (some terminals erase images under redrawn cells). *)
let sync_kitty st =
  if st.graphics = Preview.Kitty then (
    let out = Buffer.create 256 in
    let pending_id =
      Option.map (fun ((k : Preview.kitty), _, _) -> k.id) st.kitty_pending
    in
    (match st.kitty_shown with
    | Some id when Some id <> pending_id ->
        Buffer.add_string out (Preview.kitty_delete id);
        st.kitty_sent <- List.filter (( <> ) id) st.kitty_sent
    | _ -> ());
    (match st.kitty_pending with
    | Some (k, x, y) ->
        Buffer.add_string out (Printf.sprintf "\027[%d;%dH" (y + 1) (x + 1));
        if List.mem k.id st.kitty_sent then Buffer.add_string out (Preview.kitty_place k)
        else (
          Buffer.add_string out k.transmit;
          st.kitty_sent <- k.id :: st.kitty_sent);
        st.kitty_shown <- Some k.id
    | None -> st.kitty_shown <- None);
    if Buffer.length out > 0 then
      try Util.write_all Unix.stdout (Buffer.contents out) with Unix.Unix_error _ -> ())

let redraw st =
  let img, cursor = render st (Term.size st.term) in
  Term.image st.term img;
  sync_kitty st;
  Term.cursor st.term cursor

let rec loop st =
  (* Coalesce bursts of input (typing, pastes) into a single redraw. *)
  if not (Term.pending st.term) then redraw st;
  if not st.quit then (
    (if Term.pending st.term then handle_event st (Term.event st.term)
     else
       let input, _ = Term.fds st.term in
       let timeout = if st.busy <> None || st.bg_jobs > 0 then 0.1 else -1. in
       match Unix.select [ input; st.wake_r ] [] [] timeout with
       | exception Unix.Unix_error (Unix.EINTR, _, _) -> () (* SIGWINCH *)
       | [], _, _ -> st.spin <- st.spin + 1
       | ready, _, _ ->
           if List.mem st.wake_r ready then drain st;
           if List.mem input ready then handle_event st (Term.event st.term));
    loop st)

let run ~api () =
  let wake_r, wake_w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock wake_r;
  Unix.set_nonblock wake_w;
  let term = Term.create ~mouse:true ~bpaste:true () in
  let st =
    {
      api;
      term;
      wake_r;
      wake_w;
      mutex = Mutex.create ();
      queue = Queue.create ();
      files = [];
      view = [||];
      filter = "";
      sort = By_date;
      sel = 0;
      top = 0;
      list_h = 10;
      mode = Browse;
      user = None;
      status = None;
      busy = None;
      spin = 0;
      loaded = false;
      quit = false;
      paste = None;
      graphics = Preview.graphics ();
      previews = Hashtbl.create 64;
      renders = Hashtbl.create 64;
      pscroll = 0;
      bg_jobs = 0;
      kitty_pending = None;
      kitty_shown = None;
      kitty_sent = [];
    }
  in
  ignore (Thread.create Preview.prune ());
  refresh st;
  Fun.protect
    ~finally:(fun () ->
      (if st.kitty_sent <> [] then
         try Util.write_all Unix.stdout Preview.kitty_delete_all
         with Unix.Unix_error _ -> ());
      Term.release term)
    (fun () -> loop st);
  0
