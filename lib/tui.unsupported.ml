(* Fallback used when notty is unavailable (notably on Windows). *)

let available = false

let run ~api:_ () =
  prerr_endline
    "ossicli: the terminal UI is not available on this platform (it needs a POSIX \
     terminal). Use the CLI commands (`ossicli --help`) or WSL instead.";
  1
