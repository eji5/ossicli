(* Installing the agent skill (skills/ossicli/SKILL.md) for coding agents. *)

let ( let* ) = Result.bind
let name = "ossicli"
let contents = Skill_md.contents

type agent = {
  id : string;
  title : string;
  skills_dir : unit -> string;  (** directory that holds one folder per skill *)
  detect : unit -> bool;  (** does this machine look like it uses the agent? *)
  mcp_hint : string;  (** how to register the MCP server with this agent *)
}

let ( / ) = Filename.concat
let exists p = Sys.file_exists p

let claude_home () =
  match Util.getenv "CLAUDE_CONFIG_DIR" with
  | Some d -> Util.expand_tilde d
  | None -> Util.home () / ".claude"

let agents =
  [
    {
      id = "claude";
      title = "Claude Code";
      skills_dir = (fun () -> claude_home () / "skills");
      detect = (fun () -> exists (claude_home ()) || Util.find_in_path "claude" <> None);
      mcp_hint = "claude mcp add ossicli -- ossicli mcp";
    };
    {
      (* Codex's user-scoped skills live in ~/.agents/skills (formerly
         ~/.codex/skills). *)
      id = "codex";
      title = "Codex";
      skills_dir = (fun () -> Util.home () / ".agents" / "skills");
      detect =
        (fun () -> exists (Util.home () / ".codex") || Util.find_in_path "codex" <> None);
      mcp_hint = "codex mcp add ossicli -- ossicli mcp";
    };
    {
      (* Global skills shared by the Antigravity app, IDE and `agy` CLI. *)
      id = "agy";
      title = "Antigravity";
      skills_dir = (fun () -> Util.home () / ".gemini" / "config" / "skills");
      detect =
        (fun () -> exists (Util.home () / ".gemini") || Util.find_in_path "agy" <> None);
      mcp_hint =
        {|add "ossicli": { "command": "ossicli", "args": ["mcp"] } under "mcpServers" in ~/.gemini/config/mcp_config.json|};
    };
  ]

let ids = List.map (fun a -> a.id) agents
let find id = List.find_opt (fun a -> a.id = id) agents
let target_dir skills_dir = skills_dir / name
let target_file skills_dir = target_dir skills_dir / "SKILL.md"

type status = Missing | Up_to_date | Outdated | Nix_managed

let nix_managed path =
  match Unix.lstat path with
  | { st_kind = S_LNK; _ } -> (
      try Util.starts_with ~prefix:"/nix/store/" (Unix.readlink path)
      with Unix.Unix_error _ -> false)
  | _ -> false
  | exception Unix.Unix_error _ -> false

let status skills_dir =
  let f = target_file skills_dir in
  if nix_managed f then Nix_managed
  else if not (exists f) then Missing
  else match Util.read_file f with Ok s when s = contents -> Up_to_date | _ -> Outdated

let install skills_dir =
  let f = target_file skills_dir in
  match status skills_dir with
  | Nix_managed -> Error (f ^ " is managed by Nix (Home Manager); leaving it alone")
  | Up_to_date -> Ok (f, `Unchanged)
  | (Missing | Outdated) as st -> (
      let* () = Util.mkdir_p (target_dir skills_dir) in
      match Out_channel.with_open_bin f (fun oc -> output_string oc contents) with
      | () -> Ok (f, if st = Missing then `Installed else `Updated)
      | exception Sys_error e -> Error e)

let uninstall skills_dir =
  let f = target_file skills_dir in
  if nix_managed f then Error (f ^ " is managed by Nix (Home Manager); remove it there")
  else if not (exists f) then Ok (f, `Absent)
  else
    match Sys.remove f with
    | () ->
        (try Sys.rmdir (target_dir skills_dir) with Sys_error _ -> ());
        Ok (f, `Removed)
    | exception Sys_error e -> Error e
