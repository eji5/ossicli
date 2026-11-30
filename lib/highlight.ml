(* A small, dependency-free syntax highlighter for previews. It isn't a
   parser: it recognises comments, strings, numbers, keywords and
   (capitalised) types, which is enough to make most code readable. *)

type kind =
  | Plain
  | Keyword
  | Type
  | String
  | Number
  | Comment
  | Heading
  | Added
  | Removed
  | Meta

type span = kind * string

type spec = {
  line_comments : string list;
  block_comments : (string * string) list;
  strings : char list;
  strict_quote : bool;
      (** ' only starts a string when it is a char literal ('a', '\n') *)
  keywords : string list;
  types : string list;
  cap_types : bool;  (** treat Capitalised identifiers as types *)
}

type lang = Code of string * spec | Diff | Markdown

let lang_name = function Code (n, _) -> n | Diff -> "diff" | Markdown -> "markdown"

let base =
  {
    line_comments = [];
    block_comments = [];
    strings = [ '"' ];
    strict_quote = false;
    keywords = [];
    types = [];
    cap_types = false;
  }

let words s = String.split_on_char ' ' s |> List.filter (( <> ) "")

let c_like =
  {
    base with
    line_comments = [ "//" ];
    block_comments = [ ("/*", "*/") ];
    strings = [ '"'; '\'' ];
    strict_quote = true;
  }

let ocaml =
  {
    base with
    block_comments = [ ("(*", "*)") ];
    strings = [ '"'; '\'' ];
    strict_quote = true;
    cap_types = true;
    keywords =
      words
        "let in rec and match with function fun if then else begin end module struct sig \
         functor type of open include val external exception try raise when as mutable \
         private virtual method object new inherit class constraint lazy assert do done \
         for to downto while true false not or land lor lxor lsl lsr asr mod";
  }

let python =
  {
    base with
    line_comments = [ "#" ];
    strings = [ '"'; '\'' ];
    cap_types = true;
    keywords =
      words
        "def class return if elif else for while in not and or is import from as with \
         try except finally raise pass break continue lambda yield global nonlocal \
         assert del async await None True False match case self";
  }

let js =
  {
    c_like with
    strings = [ '"'; '\''; '`' ];
    strict_quote = false;
    cap_types = true;
    keywords =
      words
        "const let var function return if else for while do switch case default break \
         continue new delete typeof instanceof in of class extends super this import \
         export from as async await yield try catch finally throw null undefined true \
         false void interface type enum implements public private protected readonly \
         static declare namespace abstract keyof";
    types = words "string number boolean any unknown never object";
  }

let rust =
  {
    c_like with
    cap_types = true;
    keywords =
      words
        "fn let mut const static struct enum trait impl for in while loop if else match \
         return break continue use mod pub crate super self Self where as ref move async \
         await dyn unsafe extern type true false";
    types =
      words
        "i8 i16 i32 i64 i128 isize u8 u16 u32 u64 u128 usize f32 f64 bool char str String";
  }

let go =
  {
    c_like with
    strings = [ '"'; '\''; '`' ];
    keywords =
      words
        "func package import var const type struct interface map chan go defer return if \
         else for range switch case default break continue fallthrough select goto nil \
         true false";
    types =
      words
        "int int8 int16 int32 int64 uint uint8 uint16 uint32 uint64 float32 float64 \
         string bool byte rune error any";
  }

let c =
  {
    c_like with
    line_comments = [ "//"; "#" ];
    keywords =
      words
        "if else for while do switch case default break continue return goto struct \
         union enum typedef sizeof static extern const volatile inline auto register \
         class public private protected virtual template typename namespace using new \
         delete this true false nullptr NULL";
    types =
      words
        "void int char short long float double signed unsigned bool size_t uint8_t \
         uint16_t uint32_t uint64_t int8_t int16_t int32_t int64_t";
  }

let java =
  {
    c_like with
    cap_types = true;
    keywords =
      words
        "class interface enum extends implements public private protected static final \
         abstract new return if else for while do switch case default break continue try \
         catch finally throw throws import package this super null true false void var \
         val fun object when is in data sealed";
    types = words "int long short byte char boolean float double";
  }

let shell =
  {
    base with
    line_comments = [ "#" ];
    strings = [ '"'; '\'' ];
    keywords =
      words
        "if then else elif fi for while until do done case esac in function return local \
         export readonly set unset shift exit echo source alias";
  }

let nix =
  {
    base with
    line_comments = [ "#" ];
    block_comments = [ ("/*", "*/") ];
    strings = [ '"' ];
    keywords =
      words "let in with rec inherit if then else assert import true false null or";
  }

let sql =
  {
    base with
    line_comments = [ "--" ];
    block_comments = [ ("/*", "*/") ];
    strings = [ '\''; '"' ];
    keywords =
      List.concat_map
        (fun w -> [ w; String.lowercase_ascii w ])
        (words
           "SELECT FROM WHERE AND OR NOT INSERT INTO VALUES UPDATE SET DELETE CREATE \
            TABLE DROP ALTER INDEX JOIN LEFT RIGHT INNER OUTER ON AS GROUP BY ORDER \
            HAVING LIMIT OFFSET NULL IS IN LIKE DISTINCT UNION PRIMARY KEY FOREIGN \
            REFERENCES DEFAULT WITH RETURNING CASE WHEN THEN ELSE END");
  }

let haskell =
  {
    base with
    line_comments = [ "--" ];
    block_comments = [ ("{-", "-}") ];
    strings = [ '"'; '\'' ];
    strict_quote = true;
    cap_types = true;
    keywords =
      words
        "module where import qualified as hiding data type newtype class instance \
         deriving let in case of if then else do forall";
  }

let lua =
  {
    base with
    line_comments = [ "--" ];
    strings = [ '"'; '\'' ];
    keywords =
      words
        "local function end if then else elseif for while do repeat until return break \
         in and or not nil true false";
  }

let ruby =
  {
    python with
    keywords =
      words
        "def class module end if elsif else unless case when while until for in do \
         return yield begin rescue ensure raise self nil true false and or not require";
  }

let json = { base with keywords = words "true false null" }

let yaml =
  {
    base with
    line_comments = [ "#" ];
    strings = [ '"'; '\'' ];
    keywords = words "true false null yes no on off";
  }

let toml = { yaml with keywords = words "true false" }
let css = { base with block_comments = [ ("/*", "*/") ]; strings = [ '"'; '\'' ] }
let markup = { base with block_comments = [ ("<!--", "-->") ]; strings = [ '"'; '\'' ] }

let by_extension =
  [
    ([ "ml"; "mli"; "mll"; "mly" ], Code ("ocaml", ocaml));
    ([ "py"; "pyi" ], Code ("python", python));
    ([ "js"; "mjs"; "cjs"; "jsx"; "ts"; "tsx"; "mts" ], Code ("javascript", js));
    ([ "rs" ], Code ("rust", rust));
    ([ "go" ], Code ("go", go));
    ([ "c"; "h"; "cc"; "cpp"; "cxx"; "hpp"; "hh"; "m"; "mm" ], Code ("c", c));
    ([ "java"; "kt"; "kts"; "scala"; "cs"; "swift"; "dart" ], Code ("java", java));
    ([ "sh"; "bash"; "zsh"; "fish"; "envrc" ], Code ("shell", shell));
    ([ "nix" ], Code ("nix", nix));
    ([ "sql" ], Code ("sql", sql));
    ([ "hs" ], Code ("haskell", haskell));
    ([ "lua" ], Code ("lua", lua));
    ([ "rb" ], Code ("ruby", ruby));
    ([ "json"; "jsonc"; "geojson"; "lock" ], Code ("json", json));
    ([ "yaml"; "yml" ], Code ("yaml", yaml));
    ([ "toml"; "ini"; "cfg"; "conf" ], Code ("toml", toml));
    ([ "css"; "scss"; "less" ], Code ("css", css));
    ([ "html"; "htm"; "xml"; "svg"; "vue"; "plist" ], Code ("markup", markup));
    ([ "diff"; "patch" ], Diff);
    ([ "md"; "markdown" ], Markdown);
  ]

let of_filename name =
  match Mime.extension name with
  | None -> None
  | Some ext ->
      List.find_map
        (fun (exts, l) -> if List.mem ext exts then Some l else None)
        by_extension

(* ---------- Lexing ---------- *)

let is_ident_start c = match c with 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false
let is_ident c = is_ident_start c || match c with '0' .. '9' | '\'' -> true | _ -> false
let is_digit c = match c with '0' .. '9' -> true | _ -> false

let at s i prefix =
  let n = String.length prefix in
  i + n <= String.length s && String.sub s i n = prefix

let find_from s i sub =
  let n = String.length s and m = String.length sub in
  let rec go j =
    if j + m > n then None else if String.sub s j m = sub then Some j else go (j + 1)
  in
  go i

let tokenize spec s : span list =
  let n = String.length s in
  let out = ref [] and plain = Buffer.create 64 in
  let flush () =
    if Buffer.length plain > 0 then (
      out := (Plain, Buffer.contents plain) :: !out;
      Buffer.clear plain)
  in
  let emit k a b =
    flush ();
    out := (k, String.sub s a (b - a)) :: !out
  in
  let line_end i = match String.index_from_opt s i '\n' with Some j -> j | None -> n in
  let rec go i =
    if i >= n then ()
    else
      match List.find_opt (fun p -> at s i p) spec.line_comments with
      | Some _ when not (i > 0 && is_ident s.[i - 1]) ->
          let j = line_end i in
          emit Comment i j;
          go j
      | _ -> (
          match List.find_opt (fun (o, _) -> at s i o) spec.block_comments with
          | Some (o, c) ->
              let j =
                match find_from s (i + String.length o) c with
                | Some k -> k + String.length c
                | None -> n
              in
              emit Comment i j;
              go j
          | None ->
              let ch = s.[i] in
              if
                List.mem ch spec.strings
                && not (ch = '\'' && spec.strict_quote && not (char_literal i))
              then (
                let rec close j =
                  if j >= n then n
                  else if s.[j] = '\\' then close (j + 2)
                  else if s.[j] = ch then j + 1
                  else if s.[j] = '\n' && ch <> '`' && ch <> '"' then j
                  else close (j + 1)
                in
                let j = min n (close (i + 1)) in
                emit String i j;
                go j)
              else if is_digit ch && not (i > 0 && is_ident s.[i - 1]) then (
                let j = ref (i + 1) in
                while
                  !j < n
                  &&
                  match s.[!j] with
                  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' | 'x' | 'o' | '_' | '.' -> true
                  | _ -> false
                do
                  incr j
                done;
                emit Number i !j;
                go !j)
              else if is_ident_start ch then (
                let j = ref (i + 1) in
                while !j < n && is_ident s.[!j] do
                  incr j
                done;
                let w = String.sub s i (!j - i) in
                if List.mem w spec.keywords then emit Keyword i !j
                else if List.mem w spec.types || (spec.cap_types && ch >= 'A' && ch <= 'Z')
                then emit Type i !j
                else Buffer.add_string plain w;
                go !j)
              else (
                Buffer.add_char plain ch;
                go (i + 1)))
  and char_literal i =
    (* 'a' or '\n' or '\123' *)
    (i + 2 < n && s.[i + 1] <> '\\' && s.[i + 2] = '\'')
    || i + 3 < n
       && s.[i + 1] = '\\'
       && String.contains_from s (i + 2) '\''
       &&
       match String.index_from_opt s (i + 2) '\'' with
       | Some k -> k - i <= 5
       | None -> false
  in
  go 0;
  flush ();
  List.rev !out

(* Split spans into lines, keeping each span's kind. *)
let lines_of_spans (spans : span list) : span list list =
  let lines = ref [] and cur = ref [] in
  List.iter
    (fun (k, text) ->
      match String.split_on_char '\n' text with
      | [] -> ()
      | first :: rest ->
          if first <> "" then cur := (k, first) :: !cur;
          List.iter
            (fun piece ->
              lines := List.rev !cur :: !lines;
              cur := if piece = "" then [] else [ (k, piece) ])
            rest)
    spans;
  List.rev (List.rev !cur :: !lines)

let line_kind_diff l =
  if Util.starts_with ~prefix:"+++" l || Util.starts_with ~prefix:"---" l then Meta
  else if Util.starts_with ~prefix:"@@" l then Heading
  else if Util.starts_with ~prefix:"+" l then Added
  else if Util.starts_with ~prefix:"-" l then Removed
  else if Util.starts_with ~prefix:"diff " l || Util.starts_with ~prefix:"index " l then
    Meta
  else Plain

let markdown_lines text =
  let in_fence = ref false in
  String.split_on_char '\n' text
  |> List.map (fun l ->
      let t = String.trim l in
      if Util.starts_with ~prefix:"```" t then (
        in_fence := not !in_fence;
        [ (Meta, l) ])
      else if !in_fence then [ (String, l) ]
      else if Util.starts_with ~prefix:"#" t then [ (Heading, l) ]
      else if Util.starts_with ~prefix:">" t then [ (Comment, l) ]
      else if Util.starts_with ~prefix:"- " t || Util.starts_with ~prefix:"* " t then
        [
          (Keyword, String.sub l 0 (String.length l - String.length t + 1));
          (Plain, String.sub t 1 (String.length t - 1));
        ]
      else [ (Plain, l) ])

(* Highlight [text], returning one list of spans per line. *)
let highlight lang text : span list list =
  match lang with
  | None -> List.map (fun l -> [ (Plain, l) ]) (String.split_on_char '\n' text)
  | Some Diff ->
      List.map (fun l -> [ (line_kind_diff l, l) ]) (String.split_on_char '\n' text)
  | Some Markdown -> markdown_lines text
  | Some (Code (_, spec)) -> lines_of_spans (tokenize spec text)
