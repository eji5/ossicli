(lang dune 3.17)

(name ossicli)

(version 0.1.0)

(generate_opam_files true)

(source
 (github eji5/ossicli))

(license Unlicense)

(authors "ossicli contributors")

(maintainers "ossicli contributors")

(package
 (name ossicli)
 (synopsis "CLI, TUI, MCP server and S3 gateway for the doggo.ninja file host")
 (description
  "ossicli is a single binary with four modes for doggo.ninja: a scriptable CLI, an interactive terminal UI, a Model Context Protocol (MCP) server for AI agents, and an S3-compatible gateway for S3 tools such as rclone.")
 (depends
  (ocaml
   (>= 5.1))
  (cmdliner
   (>= 1.3))
  (yojson
   (>= 2.1))
  (notty-community
   (and
    (>= 0.2.4)
    (<> :os win32)))
  (uutf
   (>= 1.0))
  (alcotest :with-test)))
