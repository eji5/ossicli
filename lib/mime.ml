(* Pat cannot read the Content-Type header of uploads, so the MIME type is
   passed as a query parameter. Guess it from the file extension. *)

let table =
  [
    ("png", "image/png"); ("jpg", "image/jpeg"); ("jpeg", "image/jpeg");
    ("gif", "image/gif"); ("webp", "image/webp"); ("avif", "image/avif");
    ("heic", "image/heic"); ("heif", "image/heif"); ("bmp", "image/bmp");
    ("ico", "image/x-icon"); ("svg", "image/svg+xml"); ("tif", "image/tiff");
    ("tiff", "image/tiff"); ("jxl", "image/jxl");
    ("mp4", "video/mp4"); ("m4v", "video/x-m4v"); ("mov", "video/quicktime");
    ("webm", "video/webm"); ("mkv", "video/x-matroska"); ("avi", "video/x-msvideo");
    ("mp3", "audio/mpeg"); ("m4a", "audio/mp4"); ("aac", "audio/aac");
    ("wav", "audio/wav"); ("flac", "audio/flac"); ("ogg", "audio/ogg");
    ("opus", "audio/opus");
    ("txt", "text/plain"); ("log", "text/plain"); ("md", "text/markdown");
    ("markdown", "text/markdown"); ("csv", "text/csv"); ("tsv", "text/tab-separated-values");
    ("html", "text/html"); ("htm", "text/html"); ("css", "text/css");
    ("js", "text/javascript"); ("mjs", "text/javascript"); ("ts", "text/plain");
    ("ml", "text/plain"); ("mli", "text/plain"); ("py", "text/plain"); ("rs", "text/plain");
    ("go", "text/plain"); ("c", "text/plain"); ("h", "text/plain"); ("sh", "text/plain");
    ("nix", "text/plain"); ("diff", "text/plain"); ("patch", "text/plain");
    ("json", "application/json"); ("xml", "application/xml"); ("yaml", "application/yaml");
    ("yml", "application/yaml"); ("toml", "application/toml");
    ("pdf", "application/pdf"); ("zip", "application/zip"); ("gz", "application/gzip");
    ("tgz", "application/gzip"); ("tar", "application/x-tar"); ("xz", "application/x-xz");
    ("zst", "application/zstd"); ("7z", "application/x-7z-compressed");
    ("wasm", "application/wasm"); ("woff", "font/woff"); ("woff2", "font/woff2");
    ("ttf", "font/ttf"); ("otf", "font/otf");
  ]
[@@ocamlformat "disable"]

let extension name =
  match String.rindex_opt name '.' with
  | None -> None
  | Some i when i = 0 || i = String.length name - 1 -> None
  | Some i ->
      Some (String.lowercase_ascii (String.sub name (i + 1) (String.length name - i - 1)))

let of_filename name = Option.bind (extension name) (fun e -> List.assoc_opt e table)
