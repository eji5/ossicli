---
name: ossicli
description: Upload, list, inspect, download, replace and delete files on doggo.ninja (a file host) with the ossicli MCP server or CLI. Use when the user wants to share a file or text via a public link, host an image or screenshot, find or manage their doggo.ninja uploads, or check their storage usage.
---

# ossicli: doggo.ninja from agents

`ossicli` is one binary with four modes: a CLI, a terminal UI, an MCP server
(`ossicli mcp`) and an S3 gateway (`ossicli s3`). Prefer the MCP tools when they are available: `upload_file`,
`list_files` and so on, which your client may show prefixed with the server name
(e.g. `mcp__ossicli__upload_file`). Otherwise run the CLI with `--json`.

## Safety rules

- **Uploads are public.** Anyone with the URL can download the file. Never upload
  secrets, credentials, `.env` files, private keys or personal data unless the user
  explicitly asks for that specific file.
- **Ask before destructive actions.** `delete_file` / `ossicli delete` and
  `replace_file` / `ossicli replace` cannot be undone. Confirm the exact file with
  the user first, and never bulk-delete based on a guess.
- Do not print or log the user's token. Never pass it on a command line.
- Files are identified by their **short name** (e.g. `UADWzr.png`). Full URLs such as
  `https://doggo.ninja/UADWzr.png` are accepted anywhere a short name is.

## MCP tools

| Tool | Use it to | Key arguments |
| --- | --- | --- |
| `upload_file` | share a file or text | one of `path` / `content` / `content_base64`; optional `filename`, `mime_type` |
| `list_files` | browse recent uploads | `limit` (default 50, 0 = all), `search` |
| `get_file` | get metadata for one file | `short_name` |
| `download_file` | save a file locally | `short_name`, `output_path`, `overwrite` |
| `replace_file` | change contents, keep the URL | `short_name` + a content source |
| `delete_file` | delete permanently | `short_name` |
| `whoami` | username, storage used, domain | none |
| `set_preferred_domain` | `doggo.ninja` or `ninja.dog` for new URLs | `domain` |

Tips:
- To share generated text (a log, a diff, a snippet), call `upload_file` with
  `content` and a `filename` that has the right extension (`report.md`,
  `fix.diff`). The extension sets the MIME type.
- Use absolute paths for `path` and `output_path`.
- Tool results come back as JSON objects; the shareable link is the `url` field.

## CLI equivalents

Every command accepts `--json` for machine-readable output on stdout. Errors go to
stderr. Exit codes: `0` success, `1` failure, `3` missing or invalid token.

```sh
ossicli upload FILE...                 # prints one URL per file
ossicli upload --json FILE             # full file object
some-command | ossicli upload - -n out.txt   # upload stdin
ossicli list --json -n 20              # newest 20 files
ossicli list --json --search invoice   # filter by name (scans all files)
ossicli info SHORTNAME --json
ossicli download SHORTNAME -o ./path   # or -o - for stdout
ossicli replace SHORTNAME FILE
ossicli delete --yes SHORTNAME         # --yes is required when non-interactive
ossicli whoami --json
ossicli domain                         # show; `ossicli domain ninja.dog` sets it
```

Don't run `ossicli web` for the user: it puts their token on the clipboard so they
can log into the website themselves. Never run the bare `ossicli` command or
`ossicli tui` from an agent: they open the
interactive terminal UI.

## Authentication problems

If a tool or command reports that no token is configured, or exits with code `3`,
tell the user. Do not try to find the token yourself. They can fix it in any of
these ways:

- `ossicli login` (interactive). Add `--age` to encrypt the stored token with their
  SSH or age key. If they're already logged in on the website, suggest
  `ossicli login --from-web`, which takes the token from the site.
- set `DOGGO_TOKEN`, or set `DOGGO_TOKEN_FILE` to a secret file (for example an
  agenix path such as `/run/agenix/doggo-token`).
- on Nix with Home Manager: `programs.ossicli.tokenFile = config.age.secrets.<name>.path;`

The MCP server never prompts, so an age file protected by a passphrase only works
in the interactive CLI. `ossicli whoami` shows where the token comes from.

## Setup (for the user)

```sh
ossicli skill install                    # this skill, for every detected agent
claude mcp add ossicli -- ossicli mcp    # Claude Code
codex mcp add ossicli -- ossicli mcp     # Codex
```

For Antigravity, add `"ossicli": { "command": "ossicli", "args": ["mcp"] }` under
`mcpServers` in `~/.gemini/config/mcp_config.json`.
