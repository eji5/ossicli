{
  lib,
  stdenv,
  ocamlPackages,
  makeWrapper,
  curl,
  age,
  # Wrap the binary so the Nix curl/age are found when none is on PATH.
  # Release artifacts are built unwrapped, so they don't depend on the store.
  withRuntimeWrapper ? !stdenv.hostPlatform.isStatic,
  # Optional tools for TUI previews, e.g. [ chafa ffmpeg-headless ]: chafa
  # renders images, ffmpeg/ffprobe show media details and video thumbnails.
  extraTools ? [ ],
}:

let
  isStatic = stdenv.hostPlatform.isStatic;
in
ocamlPackages.buildDunePackage {
  pname = "ossicli";
  version = "0.1.0";

  # Only these paths become part of the build input; in particular `.env` and
  # any other untracked secrets never reach the world-readable Nix store.
  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../dune-project
      ../ossicli.opam
      ../bin
      ../lib
      ../test
      ../skills
    ];
  };

  minimalOCamlVersion = "5.1";

  buildInputs = with ocamlPackages; [
    cmdliner
    yojson
    notty-community
    uutf
  ];
  nativeBuildInputs = lib.optional withRuntimeWrapper makeWrapper;

  doCheck = !isStatic;
  checkInputs = [ ocamlPackages.alcotest ];
  nativeCheckInputs = [
    age
    curl
  ];

  # ossicli shells out to curl (HTTP) and age (token encryption). Prefer the
  # system curl, which uses the OS trust store, and fall back to the Nix
  # tools when nothing is on PATH.
  postInstall = ''
    install -Dm644 skills/ossicli/SKILL.md $out/share/ossicli/skills/ossicli/SKILL.md
  ''
  + lib.optionalString withRuntimeWrapper ''
    wrapProgram $out/bin/ossicli --suffix PATH : ${
      lib.makeBinPath (
        [
          curl
          age
        ]
        ++ extraTools
      )
    }
  '';

  meta = {
    description = "CLI, TUI, MCP server and S3 gateway for the doggo.ninja file host";
    mainProgram = "ossicli";
    license = lib.licenses.unlicense;
    platforms = lib.platforms.unix;
  };
}
