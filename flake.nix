{
  description = "ossicli: CLI, TUI, MCP server and S3 gateway for the doggo.ninja file host";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs =
    { self, nixpkgs }:
    let
      inherit (nixpkgs) lib;

      # x86_64-darwin was dropped from nixpkgs in 26.11; GitHub Actions builds
      # that target (and Windows) with opam instead.
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];
      forAllSystems = f: lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
    in
    {
      overlays.default = final: _prev: {
        ossicli = final.callPackage ./nix/package.nix { };
      };

      packages = forAllSystems (
        pkgs:
        let
          ossicli = pkgs.callPackage ./nix/package.nix { };
        in
        {
          inherit ossicli;
          default = ossicli;
          # With chafa (image previews) and ffmpeg (media info, video thumbnails).
          full = ossicli.override {
            extraTools = [
              pkgs.chafa
              pkgs.ffmpeg-headless
            ];
          };
        }
        // lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux rec {
          # Fully static musl binary.
          static = pkgs.pkgsStatic.callPackage ./nix/package.nix { };
          release = static;
        }
        // lib.optionalAttrs pkgs.stdenv.hostPlatform.isDarwin {
          # Only links /usr/lib/libSystem, so it runs on any recent macOS.
          release = ossicli.override { withRuntimeWrapper = false; };
        }
      );

      homeModules.default = import ./nix/hm-module.nix self;
      homeManagerModules.default = self.homeModules.default;

      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell {
          packages = with pkgs.ocamlPackages; [
            ocaml
            dune_3
            findlib
            cmdliner
            yojson
            notty-community
            uutf
            alcotest
            ocaml-lsp
            ocamlformat
            utop
            pkgs.curl
            pkgs.age
            pkgs.jq
          ];
        };
      });

      checks = forAllSystems (pkgs: {
        ossicli = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
      });

      formatter = forAllSystems (pkgs: pkgs.nixfmt);
    };
}
