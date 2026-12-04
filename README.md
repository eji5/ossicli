# ossicli

A client for [doggo.ninja](https://doggo.ninja), [Kognise](https://kognise.dev)'s file host, written in
OCaml. One binary, four modes:

| Mode | Start it with | For |
| --- | --- | --- |
| **TUI** | `ossicli` | browsing and previewing files (images, highlighted code, media info), uploading by drag and drop, copying links |
| **CLI** | `ossicli upload FILE`, `ossicli list`, … | scripts and quick one-offs, with `--json` everywhere |
| **MCP** | `ossicli mcp` | AI agents (Claude Code, Claude Desktop, any MCP client) |
| **S3** | `ossicli s3` | S3 tools: rclone (including FUSE mounts), aws-cli, s3fs, SDKs |

Inspired by [bone](https://github.com/doggo-ninja/bone), the macOS GUI client.

```console
$ ossicli upload screenshot.png
https://doggo.ninja/UADWzr.png
$ ossicli list -n 3
SHORT NAME     SIZE  HITS  UPDATED           NAME
UADWzr.png   12 KiB     2  2026-11-30 06:12  screenshot.png
...
```

## Install

### Nix (recommended)

```sh
nix run github:eji5/ossicli              # try it
nix profile add github:eji5/ossicli      # install into your profile
nix profile add github:eji5/ossicli#full # ...with chafa + ffmpeg for TUI previews
```

In a flake-based NixOS, nix-darwin or Home Manager configuration:

```nix
{
  inputs.ossicli.url = "github:eji5/ossicli";

  outputs = { nixpkgs, ossicli, ... }: {
    # Option A: the overlay provides pkgs.ossicli
    nixpkgs.overlays = [ ossicli.overlays.default ];
    environment.systemPackages = [ pkgs.ossicli ];

    # Option B: the Home Manager module (see below)
    home-manager.users.me.imports = [ ossicli.homeModules.default ];
  };
}
```

#### Home Manager module

```nix
programs.ossicli = {
  enable = true;

  # Token from agenix or sops-nix (read at runtime, never copied to the store):
  tokenFile = config.age.secrets.doggo-token.path;

  # ...or let ossicli decrypt an age file itself with your SSH key:
  # age.file = ./secrets/doggo-token.age;   # the same file agenix uses
  # age.identity = "~/.ssh/id_ed25519";

  skill.agents = [ "claude" "codex" "agy" ];   # install the agent skill
  previewTools = [ pkgs.chafa pkgs.ffmpeg-headless ];  # optional, for TUI previews
};
```

The package wraps `ossicli` so `curl` and `age` from Nix are used when your system
has none. Preview tools are added to that wrapper only, so they don't land on your
`PATH`. The flake exposes `packages.<system>.{default,full,static,release}` for
`x86_64-linux`, `aarch64-linux` and `aarch64-darwin`.

### Prebuilt binaries

Every tagged release on GitHub ships:

| Platform | Artifact | Notes |
| --- | --- | --- |
| Linux x86_64 / aarch64 | `ossicli-vX-{x86_64,aarch64}-linux.tar.gz` | fully static (musl) |
| macOS Apple Silicon / Intel | `ossicli-vX-{aarch64,x86_64}-darwin.tar.gz` | links only system libraries |
| Windows x86_64 | `ossicli-vX-x86_64-windows.zip` | CLI + MCP (no TUI); also runs on Windows on ARM via emulation |

### From source (opam)

```sh
opam install . --deps-only
dune build --profile release
./_build/install/default/bin/ossicli --version
```

## Logging in

Get a token from doggo.ninja, then:

```sh
ossicli login            # paste the token (input hidden); verified against the API
ossicli login --from-web # take it from the website you're already logged into
ossicli login --age      # same, but stored age-encrypted to ~/.ssh/id_ed25519
ossicli whoami           # who am I, how much storage, where the token came from
```

The token is looked up in this order:

1. `DOGGO_TOKEN`
2. `DOGGO_TOKEN_FILE`: a file containing the token, e.g. `/run/agenix/doggo-token`.
   Files ending in `.age` are decrypted with age.
3. The config file `~/.config/ossicli/config.json` (or `$XDG_CONFIG_HOME/ossicli/`,
   `%APPDATA%\ossicli\` on Windows, or `$OSSICLI_CONFIG`), containing one of:
   - `"token": "…"`, the token itself
   - `"token_file": "/run/agenix/doggo-token"`, a pointer, as for `DOGGO_TOKEN_FILE`
   - `"age": { "file": "token.age", "identity": "~/.ssh/id_ed25519" }`

### Encryption with age / agenix

Encryption is delegated to [age](https://age-encryption.org) (or
[rage](https://github.com/str4d/rage)), so encrypted tokens are ordinary age files:

- `ossicli login --age` encrypts to your SSH key (`~/.ssh/id_ed25519`, then
  `~/.ssh/id_rsa`) or an age key (`~/.config/age/keys.txt`). Use `--age-identity`,
  `--age-recipient` or `--age-passphrase` for other setups.
- An existing **agenix** secret works directly. Point the `age` config (or
  `programs.ossicli.age.file`) at the `.age` file that `secrets.nix` encrypts to your
  SSH key. Alternatively, point `tokenFile` / `DOGGO_TOKEN_FILE` at the decrypted path
  agenix creates at activation.
- Passphrase-protected keys and files work in the CLI and TUI, where age can prompt.
  The MCP server never prompts, so for agents use an unencrypted identity, the
  decrypted agenix path, or `DOGGO_TOKEN`.

### Permissions

Whether the token is encrypted or not, every file that holds it must be readable
only by you:

- Everything ossicli writes (config, `token.age`) is created with mode `0600`
  inside a `0700` directory, written atomically.
- ossicli refuses to read a token file, plaintext or `.age`, that is owned by
  someone else or accessible to group/others, and prints the `chmod` that fixes it
  (like ssh does with private keys).
- The config file must never be writable by others: whoever can edit it could
  redirect `api_url` and capture your token. A config that only points elsewhere
  (`token_file`, `age`) may be world-readable, which is how Home Manager links it
  from the Nix store.
- The token is never put on a command line. It reaches curl through a config piped
  to curl's stdin, so it doesn't show up in `ps`.

On Windows, files live under `%APPDATA%`, which is private to your account; POSIX
mode checks don't apply there.

## CLI

```sh
ossicli upload a.png b.mp4         # one URL per line; -c copies them to the clipboard
cat notes.md | ossicli upload - -n notes.md
ossicli list                       # newest 50; -a for all, -s TEXT to search, -q for names only
ossicli info UADWzr.png            # also accepts the full URL
ossicli download UADWzr.png -o ~/Downloads/
ossicli open UADWzr.png            # in the browser
ossicli replace UADWzr.png new.png # same URL, new contents
ossicli delete UADWzr.png          # asks first; --yes for scripts
ossicli domain ninja.dog           # preferred domain for new URLs
ossicli web                        # log into the doggo.ninja website (see below)
```

**Logging into the website.** doggo.ninja keeps its login in the browser's local
storage, which nothing outside the site can write. `ossicli web` copies a one-line
`localStorage.setItem("token", …)` script to the clipboard and opens the site. Paste
it into the developer console (⌥⌘J in Chrome on macOS, Ctrl+Shift+J elsewhere) and
press Enter. `--domain ninja.dog` picks the other domain, and `--print` prints the
script instead of copying it.

The other way around, `ossicli login --from-web` copies
`copy(localStorage.getItem("token"))` and opens the site. Paste it into the console
there; it puts your token on the clipboard. Press Enter back in the terminal and
ossicli reads the token, verifies it, saves it (`--age` works here too) and clears
the clipboard.

Add `--json` to any command for machine-readable output. Exit codes: `0` ok, `1`
error, `3` no or invalid token. `ossicli <command> --help` has the details.

## TUI

Run `ossicli` with no arguments. Press `?` for help.

| Key | Action |
| --- | --- |
| `↑↓` / `j k`, `PgUp PgDn`, `g G` | move |
| `⏎` | file details |
| `p` / `Space` | **preview**; `←→` step through files, `↑↓` scroll |
| `u` | upload (Tab completes paths). **Dragging files into the terminal also works.** |
| `c` | copy URL (uploads are copied automatically) |
| `o` | open in browser |
| `w` | save to disk |
| `R` | replace contents |
| `d` | delete (asks first) |
| `/` | filter, `s` sort, `r` refresh, `q` quit |

The mouse works too: scroll, and click to select. The TUI isn't available on Windows.

### Previews

| File | Preview | Needs |
| --- | --- | --- |
| Code and text | syntax highlighting (OCaml, Python, JS/TS, Rust, Go, C/C++, Java/Kotlin, shell, Nix, SQL, Haskell, Lua, Ruby, JSON, YAML, TOML, CSS, HTML/XML, Markdown, diffs), line numbers; only the first 256 KiB is fetched | nothing |
| Images | real pixels in kitty, Ghostty and WezTerm (kitty graphics protocol); colored Unicode blocks in any other terminal | PNG: nothing in kitty-protocol terminals; otherwise [chafa](https://hpjansson.org/chafa/) |
| Video | duration, codecs, resolution and a thumbnail frame, read from the URL without downloading the file | ffmpeg (`ffprobe` + `ffmpeg`) |
| Audio | duration, codec, sample rate, channels | ffmpeg (`ffprobe`) |

Terminals can't play audio or video, so press `o` to open those in the browser.
Inside tmux, screen or zellij, images fall back to blocks because multiplexers don't
forward the graphics protocol. Set `OSSICLI_GRAPHICS=kitty` or `blocks` to override
the detection. Previews are cached in `~/.cache/ossicli/previews` and pruned after
a week.

## MCP server

```sh
claude mcp add ossicli -- ossicli mcp     # Claude Code
codex mcp add ossicli -- ossicli mcp      # Codex
```

Antigravity (`~/.gemini/config/mcp_config.json`), Claude Desktop and other clients:

```json
{
  "mcpServers": {
    "ossicli": { "command": "ossicli", "args": ["mcp"] }
  }
}
```

Tools: `upload_file` (from a path, text `content`, or `content_base64`),
`list_files`, `get_file`, `download_file`, `replace_file`, `delete_file`, `whoami`
and `set_preferred_domain`. Each tool carries read-only/destructive annotations and
returns structured JSON. Protocol versions 2024-11-05 through 2025-11-25 are
supported.

### Agent skill

[`skills/ossicli/SKILL.md`](skills/ossicli/SKILL.md) teaches agents how and when to
use the MCP tools or the CLI, including the safety rules: uploads are public, and
deletes need confirmation. It is embedded in the binary:

```sh
ossicli skill install                # for every agent detected on this machine
ossicli skill install -a codex       # or pick: claude, codex, agy, all
ossicli skill status                 # where it is installed
ossicli skill uninstall
ossicli skill                        # print it
```

| Agent | `--agent` | Installed to |
| --- | --- | --- |
| Claude Code | `claude` | `~/.claude/skills/ossicli/` (respects `$CLAUDE_CONFIG_DIR`) |
| Codex | `codex` | `~/.agents/skills/ossicli/` |
| Antigravity (app, IDE, `agy` CLI) | `agy` | `~/.gemini/config/skills/ossicli/` |

With Home Manager, use `programs.ossicli.skill.agents = [ "claude" "codex" "agy" ];`.

## S3 gateway

`ossicli s3` runs a local S3-compatible endpoint backed by doggo.ninja, so anything
that speaks S3 can use your files. In particular, `rclone mount` turns it into a
FUSE filesystem, and `rclone serve webdav|sftp|ftp` can re-export it.

```sh
ossicli s3                       # http://127.0.0.1:9000, bucket "doggo"
ossicli s3 credentials           # keys plus ready-to-paste rclone / aws / s3fs / mount-s3 setup

rclone config create doggo s3 provider=Other endpoint=http://127.0.0.1:9000 \
    access_key_id=… secret_access_key=… force_path_style=true no_check_bucket=true
rclone mount doggo:doggo ~/doggo --vfs-cache-mode writes
aws --endpoint-url http://127.0.0.1:9000 s3 ls s3://doggo/
```

How doggo.ninja maps onto S3:

- **One bucket, keyed by file name.** Object keys are the files' original names, and
  `/` in a name acts as a directory (`aws s3 ls`, `rclone lsd`). When several files
  share a name, the newest gets it and older ones appear as `name (shortName).ext`.
- **Overwriting keeps the URL.** Writing to an existing key replaces the file in
  place. Writing a new key uploads a new file. Copies and renames upload a new file
  with a new URL, because Pat has no server-side copy or rename yet.
- **Everything you write is public**, just like any other upload.
- **Reads go through a cache.** The file host ignores HTTP Range requests, so the
  gateway downloads each file once into `~/.cache/ossicli/s3` and serves ranged and
  concurrent reads from it, starting as soon as the bytes arrive.
- **Local state.** Pat stores no checksums or custom metadata, so ETags (MD5) and
  `x-amz-meta-*` (such as rclone's modification times) of objects written through the
  gateway are kept in `~/.local/state/ossicli/s3-state.json`. Other objects get a
  stable multipart-style ETag that clients don't treat as an MD5. Every object also
  carries `x-amz-meta-doggo-url` with its public link.
- **Empty directories** (`mkdir` through a mount) last only while the gateway runs.

Requests are authenticated with AWS Signature V4 (headers or presigned URLs). The
credentials are generated on first use and stored in
`~/.config/ossicli/s3-credentials.json` (mode 600). You can also set
`OSSICLI_S3_ACCESS_KEY`/`OSSICLI_S3_SECRET_KEY`. `--read-only` rejects writes,
`--ignore-macos-metadata` accepts but never uploads the files macOS puts on mounted
volumes (`._*` AppleDouble files, `.DS_Store`, `.Trashes`, …; use it when the bucket
is mounted in Finder, where each would otherwise become a public file, and give the
rclone remote `no_head=true` so rclone doesn't look for the dropped files), and
`--no-auth` (loopback only) accepts unsigned requests, but then any local process
could use your token. Supported operations: list buckets and objects (v1 and v2,
delimiters, paging), head, get (ranges), put, copy, delete, batch delete and
multipart uploads.

With Home Manager, `programs.ossicli.s3.enable = true;` runs the gateway in the
background (a launchd agent on macOS, a systemd user service on Linux), with
`listen`, `bucket`, `readOnly` and `extraArgs` options.

## Environment

| Variable | Purpose |
| --- | --- |
| `DOGGO_TOKEN` | the token |
| `DOGGO_TOKEN_FILE` | file with the token (`.age` is decrypted) |
| `OSSICLI_AGE_IDENTITY` | identity used for `.age` token files |
| `OSSICLI_CONFIG` | config file path |
| `OSSICLI_API_URL` | API base URL (default `https://pat.doggo.ninja`) |
| `OSSICLI_CURL`, `OSSICLI_AGE` | curl / age executables |
| `OSSICLI_GRAPHICS` | TUI image previews: `kitty` or `blocks` (auto-detected) |
| `OSSICLI_S3_ACCESS_KEY`, `OSSICLI_S3_SECRET_KEY` | S3 gateway credentials (instead of the generated ones) |
| `NO_COLOR` | disable colors |

## How it works

- **API:** [Pat](https://pat.doggo.ninja/v1/docs), doggo.ninja's public API: `GET
  /v1/me`, `GET /v1/files`, `POST /v1/upload`, `GET|PUT|DELETE /v1/file/{shortName}`,
  `POST /v1/domain`.
- **HTTP** goes through the `curl` executable (as opam does): system TLS trust
  store, proxies and HTTP/2 come for free, uploads stream from disk with progress,
  and the binary stays free of C dependencies, which makes static builds trivial.
  curl ships with macOS, Windows 10+ and practically every Linux distribution.
- **Previews** use optional tools in the same way: chafa decodes images, ffmpeg
  probes media. The syntax highlighter and the kitty graphics encoder are built in.
- **Libraries:** cmdliner, yojson, notty (TUI), uutf.

## Development

```sh
nix develop          # OCaml 5, dune, ocaml-lsp, ocamlformat, curl, age
dune build
dune test
dune fmt
nix flake check      # build + tests in the sandbox
```

CI (`.github/workflows/ci.yml`) builds and tests on Linux x86_64/aarch64 and macOS
arm64 through the flake, and on macOS Intel and Windows through opam. It also checks
that the Windows binary runs on a Windows-on-ARM runner. Pushing a `v*` tag runs
`release.yml`, which builds every artifact above and publishes a GitHub release
with `SHA256SUMS`.

x86_64-darwin isn't in the flake because nixpkgs dropped it in 26.11; its release
binary is built with opam instead.

## License

[The Unlicense](LICENSE): ossicli is released into the public domain.
