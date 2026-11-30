# Home Manager module: `programs.ossicli`.
#
#   programs.ossicli = {
#     enable = true;
#     # Either point at a decrypted secret managed by agenix / sops-nix ...
#     tokenFile = config.age.secrets.doggo-token.path;
#     # ... or let ossicli decrypt an age file on demand with your SSH key:
#     # age.file = ./secrets/doggo-token.age;
#     # age.identity = "~/.ssh/id_ed25519";
#     skill.agents = [ "claude" "codex" "agy" ];
#   };
self:
{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.programs.ossicli;
  inherit (lib)
    literalExpression
    mkEnableOption
    mkIf
    mkOption
    types
    ;

  configDir = "${config.xdg.configHome}/ossicli";

  package =
    if cfg.previewTools != [ ] && cfg.package ? override then
      cfg.package.override { extraTools = cfg.previewTools; }
    else
      cfg.package;

  s3Command = [
    "${package}/bin/ossicli"
    "s3"
    "serve"
    "--listen"
    cfg.s3.listen
    "--bucket"
    cfg.s3.bucket
  ]
  ++ lib.optional cfg.s3.readOnly "--read-only"
  ++ cfg.s3.extraArgs;

  # Global skill directories, relative to $HOME.
  skillDirs = {
    claude = ".claude/skills";
    codex = ".agents/skills";
    agy = ".gemini/config/skills";
  };

  settings = lib.filterAttrs (_: v: v != null) {
    token_file = cfg.tokenFile;
    age =
      if cfg.age.file == null then
        null
      else
        lib.filterAttrs (_: v: v != null) {
          file = "${configDir}/token.age";
          inherit (cfg.age) identity;
        };
    api_url = cfg.apiUrl;
  };
in
{
  options.programs.ossicli = {
    enable = mkEnableOption "ossicli, the doggo.ninja CLI, TUI, MCP server and S3 gateway";

    package = mkOption {
      type = types.package;
      default = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
      defaultText = literalExpression "ossicli.packages.\${system}.default";
      description = "The ossicli package to install.";
    };

    tokenFile = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = literalExpression "config.age.secrets.doggo-token.path";
      description = ''
        Path to a file containing the doggo.ninja token, read at runtime and never
        copied into the Nix store. Use this with agenix or sops-nix. The file must be
        readable only by you (agenix and sops-nix default to mode 0400). Paths ending
        in `.age` are decrypted with age. `$VAR` and agenix's
        `$(getconf DARWIN_USER_TEMP_DIR)` are expanded.
      '';
    };

    age = {
      file = mkOption {
        type = types.nullOr types.path;
        default = null;
        example = literalExpression "./secrets/doggo-token.age";
        description = ''
          An age-encrypted token, for example the same `.age` file agenix uses. It is
          installed to {file}`~/.config/ossicli/token.age` with mode 0600 on activation
          and decrypted on demand with {option}`programs.ossicli.age.identity`.
        '';
      };
      identity = mkOption {
        type = types.nullOr types.str;
        default = null;
        example = "~/.ssh/id_ed25519";
        description = ''
          age or SSH identity used to decrypt {option}`programs.ossicli.age.file`.
          Defaults to the first of ~/.ssh/id_ed25519, ~/.ssh/id_rsa and
          ~/.config/age/keys.txt.
        '';
      };
    };

    previewTools = mkOption {
      type = types.listOf types.package;
      default = [ ];
      example = literalExpression "[ pkgs.chafa pkgs.ffmpeg-headless ]";
      description = ''
        Extra tools made available to ossicli (only) for TUI previews: `chafa` renders
        images in any terminal (kitty, Ghostty and WezTerm can show PNGs without it),
        and `ffmpeg` adds media details and video thumbnails.
      '';
    };

    s3 = {
      enable = mkEnableOption ''
        the ossicli S3 gateway as a background service (a launchd agent on macOS, a
        systemd user service on Linux). Run `ossicli s3 credentials` for the keys and
        client setup. The service can't prompt, so the token must not need a passphrase
      '';
      listen = mkOption {
        type = types.str;
        default = "127.0.0.1:9000";
        description = "Address the gateway listens on.";
      };
      bucket = mkOption {
        type = types.str;
        default = "doggo";
        description = "Name of the single bucket the gateway exposes.";
      };
      readOnly = mkOption {
        type = types.bool;
        default = false;
        description = "Reject uploads, overwrites and deletes.";
      };
      extraArgs = mkOption {
        type = types.listOf types.str;
        default = [ ];
        example = [ "--quiet" ];
        description = "Extra arguments for `ossicli s3 serve`.";
      };
    };

    apiUrl = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "https://pat.doggo.ninja";
      description = "Override the Pat API base URL.";
    };

    skill.agents = mkOption {
      type = types.listOf (
        types.enum [
          "claude"
          "codex"
          "agy"
        ]
      );
      default = [ ];
      example = [
        "claude"
        "codex"
        "agy"
      ];
      description = ''
        Coding agents to install the ossicli skill (SKILL.md) for:
        `claude` (Claude Code, {file}`~/.claude/skills`), `codex` (Codex,
        {file}`~/.agents/skills`) and `agy` (Antigravity app, IDE and CLI,
        {file}`~/.gemini/config/skills`).
      '';
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = !(cfg.tokenFile != null && cfg.age.file != null);
        message = "programs.ossicli: set at most one of `tokenFile` and `age.file`.";
      }
    ];

    home.packages = [ package ] ++ lib.optionals (!(cfg.package ? override)) cfg.previewTools;

    # The S3 gateway as a background service.
    systemd.user.services.ossicli-s3 = mkIf (cfg.s3.enable && pkgs.stdenv.hostPlatform.isLinux) {
      Unit.Description = "ossicli S3 gateway for doggo.ninja";
      Service = {
        ExecStart = lib.escapeShellArgs s3Command;
        Restart = "on-failure";
        RestartSec = 5;
      };
      Install.WantedBy = [ "default.target" ];
    };

    launchd.agents.ossicli-s3 = mkIf (cfg.s3.enable && pkgs.stdenv.hostPlatform.isDarwin) {
      enable = true;
      config = {
        ProgramArguments = s3Command;
        RunAtLoad = true;
        KeepAlive = true;
        StandardOutPath = "${config.home.homeDirectory}/Library/Logs/ossicli-s3.log";
        StandardErrorPath = "${config.home.homeDirectory}/Library/Logs/ossicli-s3.log";
      };
    };

    # Contains no secrets (only pointers), so a read-only store symlink is fine.
    # ossicli still refuses to use it if anyone else could modify it.
    xdg.configFile."ossicli/config.json" = mkIf (settings != { }) {
      text = builtins.toJSON settings;
    };

    home.activation.ossicliToken = mkIf (cfg.age.file != null) (
      lib.hm.dag.entryAfter [ "writeBoundary" ] ''
        run install -d -m 700 ${lib.escapeShellArg configDir}
        run install -m 600 ${cfg.age.file} ${lib.escapeShellArg "${configDir}/token.age"}
      ''
    );

    home.file = lib.listToAttrs (
      map (agent: {
        name = "${skillDirs.${agent}}/ossicli/SKILL.md";
        value.source = "${package}/share/ossicli/skills/ossicli/SKILL.md";
      }) cfg.skill.agents
    );
  };
}
