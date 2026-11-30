(* Parse text with ANSI SGR color sequences (e.g. chafa's block-art output)
   into styled spans, so it can be re-rendered by the TUI instead of being
   written to the terminal raw. *)

type color = Rgb of int * int * int | Index of int
type style = { fg : color option; bg : color option; bold : bool; reverse : bool }

let plain = { fg = None; bg = None; bold = false; reverse = false }

type line = (style * string) list

let apply_sgr st params =
  let rec go st = function
    | [] -> st
    | 0 :: rest -> go plain rest
    | 1 :: rest -> go { st with bold = true } rest
    | 22 :: rest -> go { st with bold = false } rest
    | 7 :: rest -> go { st with reverse = true } rest
    | 27 :: rest -> go { st with reverse = false } rest
    | 39 :: rest -> go { st with fg = None } rest
    | 49 :: rest -> go { st with bg = None } rest
    | 38 :: 2 :: r :: g :: b :: rest -> go { st with fg = Some (Rgb (r, g, b)) } rest
    | 48 :: 2 :: r :: g :: b :: rest -> go { st with bg = Some (Rgb (r, g, b)) } rest
    | 38 :: 5 :: n :: rest -> go { st with fg = Some (Index n) } rest
    | 48 :: 5 :: n :: rest -> go { st with bg = Some (Index n) } rest
    | n :: rest when n >= 30 && n <= 37 -> go { st with fg = Some (Index (n - 30)) } rest
    | n :: rest when n >= 40 && n <= 47 -> go { st with bg = Some (Index (n - 40)) } rest
    | n :: rest when n >= 90 && n <= 97 ->
        go { st with fg = Some (Index (n - 90 + 8)) } rest
    | n :: rest when n >= 100 && n <= 107 ->
        go { st with bg = Some (Index (n - 100 + 8)) } rest
    | _ :: rest -> go st rest
  in
  go st (match params with [] -> [ 0 ] | p -> p)

let parse (s : string) : line list =
  let n = String.length s in
  let lines = ref [] and cur = ref [] and buf = Buffer.create 64 in
  let st = ref plain in
  let flush () =
    if Buffer.length buf > 0 then (
      cur := (!st, Buffer.contents buf) :: !cur;
      Buffer.clear buf)
  in
  let newline () =
    flush ();
    lines := List.rev !cur :: !lines;
    cur := []
  in
  let rec go i =
    if i < n then
      match s.[i] with
      | '\027' when i + 1 < n && s.[i + 1] = '[' ->
          (* CSI: parameters, then a final byte in 0x40..0x7e *)
          let j = ref (i + 2) in
          while !j < n && not (Char.code s.[!j] >= 0x40 && Char.code s.[!j] <= 0x7e) do
            incr j
          done;
          if !j < n && s.[!j] = 'm' then (
            let params =
              String.sub s (i + 2) (!j - i - 2)
              |> String.split_on_char ';'
              |> List.filter_map (fun p -> if p = "" then Some 0 else int_of_string_opt p)
            in
            flush ();
            st := apply_sgr !st params);
          go (!j + 1)
      | '\027' ->
          (* other escapes (OSC, APC, ...): skip to the terminator *)
          let rec skip j =
            if j >= n then n
            else if s.[j] = '\007' then j + 1
            else if s.[j] = '\027' && j + 1 < n && s.[j + 1] = '\\' then j + 2
            else skip (j + 1)
          in
          go (skip (i + 2))
      | '\n' ->
          newline ();
          go (i + 1)
      | '\r' -> go (i + 1)
      | c when Char.code c < 0x20 -> go (i + 1)
      | c ->
          Buffer.add_char buf c;
          go (i + 1)
  in
  go 0;
  flush ();
  if !cur <> [] then lines := List.rev !cur :: !lines;
  List.rev !lines
