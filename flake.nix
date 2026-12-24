{
  inputs = {
    nixpkgs.url = "github:nix-ocaml/nix-overlays";
    ocaml-trunk = {
      url = "github:ocaml/ocaml/trunk";
      flake = false;
    };
    revdeps-dune = {
      url = "github:ocaml/dune";
      flake = false;
    };
  };

  nixConfig = {
    extra-substituters = "https://anmonteiro.nix-cache.workers.dev";
    extra-trusted-public-keys = "ocaml.nix-cache.com-1:/xI2h2+56rwFfKyyFVbkJSeGqSIYMC/Je+7XXqGKDIY=";
  };

  outputs =
    {
      self,
      nixpkgs,
      ocaml-trunk,
      revdeps-dune,
    }:
    let
      pkgsFor =
        system: framePointerSupport:
        nixpkgs.legacyPackages.${system}.appendOverlays [
          (self: super: {
            ocamlPackages = super.ocaml-ng.ocamlPackages_5_5_no_flambda.overrideScope (
              oself: osuper: {
                ocaml = osuper.ocaml.override {
                  inherit framePointerSupport;
                };
                # Templates the cross-compiled dune binary used by
                # `windows-static`. Lives at the top-level scope so
                # `nix-overlays`' cross-overlay sees it during scope
                # construction and `fixOCamlPackage` can pair the cross
                # derivation with this native template via
                # `findNativePackage`.
                dune_target = oself.callPackage ./nix/dune-target.nix {
                  duneForBuild = oself.dune_3;
                };
              }
            );
            # Keep `ocaml-ng.ocamlPackages_5_5` in sync with the override
            # above. nix-overlays' `cross/ocaml.nix:46` looks up the native
            # OCaml via `buildPackages.ocaml-ng."ocamlPackages_5_5"`, so
            # without this the cross-target side uses our overridden ocaml
            # while the native side (used to build findlib's `nativeBuild-
            # Inputs` etc.) uses the unoverridden ocaml+flambda — the
            # mismatch shows up as cross `ocamlopt` rejecting native
            # `topdirs.cmx` ("not a compilation unit description").
            ocaml-ng = super.ocaml-ng // {
              ocamlPackages_5_5 = self.ocamlPackages;
            };
          })
        ];
      forAllSystems =
        f: nixpkgs.lib.genAttrs nixpkgs.lib.systems.flakeExposed (system: f (pkgsFor system false));
    in
    {
      formatter = forAllSystems (pkgs: pkgs.nixfmt);

      # ocamlPackages with dune_3 replaced by specified source
      #
      # IMPORTANT: revdeps-dune input must be overridden, the default is likely stale
      #
      # Usage:
      #
      # Build lwt with current version of dune
      # $ nix build .#revdeps.x86_64-linux.lwt --override-input revdeps-dune path:.
      #
      # Build base and core with dune 3.20.2
      # $ nix build .#revdeps.x86_64-linux.{base,core} --override-input revdeps-dune github:ocaml/dune/3.20.2
      #
      # Build lwt with a specific commit (useful for bisection)
      # $ nix build .#revdeps.x86_64-linux.lwt --override-input revdeps-dune github:ocaml/dune/a1b2c3d
      revdeps = forAllSystems (
        pkgs:
        import ./nix/revdeps.nix {
          inherit nixpkgs revdeps-dune pkgs;
        }
      );

      packages =
        let
          # The last nixpkgs release with x86_64-darwin.
          nixpkgsIntelDarwin = builtins.getFlake "github:NixOS/nixpkgs/fca2dbd4c00c3063235e56bb91758e24fc67b7b8?narHash=sha256-uH9LkreZXkpZXD0QOXBkQWnAHhlVuT0wUABFw7AN9BU%3D";
        in
        {
          x86_64-darwin.dune =
            (import ./nix/dune-package.nix {
              nixpkgs.inputs.nixpkgs = nixpkgsIntelDarwin;
              pkgs = nixpkgsIntelDarwin.legacyPackages.x86_64-darwin;
              src = ./.;
            }).default;
        }
        // forAllSystems (
          pkgs:
          let
            dune-package = import ./nix/dune-package.nix {
              inherit nixpkgs pkgs;
              src = ./.;
            };
          in
          rec {
            inherit (dune-package)
              default
              monitor
              monitor-static
              musl-static
              windows-static
              ;
            dune = default;
            dune-static = musl-static;
          }
        );

      devShells = forAllSystems (
        pkgs:
        let
          INSIDE_NIX = "true";
          ocamlformatAttr =
            let
              lists = pkgs.lib.lists;
              strings = pkgs.lib.strings;
              ocamlformat_config = strings.splitString "\n" (builtins.readFile ./.ocamlformat);
              prefix = "version=";
              ocamlformat_version_pred = line: strings.hasPrefix prefix line;
              version_line = lists.findFirst ocamlformat_version_pred "not_found" ocamlformat_config;
              version_string = strings.removePrefix prefix version_line;
              ocamlformat_attr = builtins.replaceStrings [ "." ] [ "_" ] version_string;
            in
            "ocamlformat_" + ocamlformat_attr;
          ocamlformat = pkgs.ocamlPackages.${ocamlformatAttr};
          docInputs = with pkgs.python3.pkgs; [
            sphinx
            furo
            sphinx-copybutton
            sphinx-design
            myst-parser
          ];
          testDeps = import ./nix/test-deps.nix { inherit pkgs ocamlformat; };
          shardNames = builtins.attrNames testDeps.shards;
          sourceDune = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
          makeDuneDevShellWith =
            pkgs:
            import ./nix/dev-shell.nix {
              inherit pkgs INSIDE_NIX shardNames;
              ocamlformat = pkgs.ocamlPackages.${ocamlformatAttr};
            };
          makeDuneDevShell = makeDuneDevShellWith pkgs;
          defaultShell = {
            extraBuildInputs =
              pkgs:
              (with pkgs; [
                # dev tools
                ccls
              ])
              ++ (with pkgs.ocamlPackages; [
                core_bench
                ocaml-index
                ocaml-lsp
                patdiff
              ])
              ++ docInputs
              ++ [ pkgs.python3.pkgs.sphinx-autobuild ];
            meta.description = ''
              The development shell for building and testing Dune: the
              packages of the core shell and of every shard shell, plus
              development tools.
            '';
          };

        in
        {
          doc = pkgs.mkShell {
            inherit INSIDE_NIX;
            buildInputs = docInputs;
            meta.description = ''
              Provides a shell environment suitable for building the Dune
              documentation website (e.g. `make doc`).
            '';
          };

          fmt = pkgs.mkShell {
            inherit INSIDE_NIX;
            nativeBuildInputs = [ ocamlformat ];
            inputsFrom = [
              pkgs.dune_3
            ];
            buildInputs = with pkgs.ocamlPackages; [
              csexp
              pp
              # Some additional dependencies are needed because formatting
              # promoted files in boot/ requires building them first
              ppx_expect
              ppx_optcomp
              re
              findlib
            ];
            meta.description = ''
              Provides a shell environment suitable for formatting the Dune
              codebase source code (e.g. with `make fmt`).
            '';
          };

          core = makeDuneDevShell {
            shards = [ ];
            meta.description = ''
              Provides a shell environment with what the core tests need
              (`make test-core`), but not the tools of the external projects
              that the shards test.
            '';
          };

          slim = makeDuneDevShell {
            shards = pkgs.lib.remove "melange" shardNames;
            meta.description = ''
              Provides a minimal shell environment built purely from nixpkgs
              that can run the testsuite (except the melange tests).
            '';
          };
          slim-melange = makeDuneDevShell {
            meta.description = ''
              Provides a minimal shell environment built purely from nixpkgs
              that can run the test suite
            '';
          };
          slim-opam =
            with pkgs;
            mkShell {
              inherit INSIDE_NIX;
              nativeBuildInputs = [
                nodejs-slim
                opam
              ]
              ++ testDeps.core.nativeBuildInputs;
              meta.description = ''
                provides a shell with just `opam` and minimal (external)
                dependencies to run the testsuite.";
              '';
            };

          inherit (import ./nix/devShells/rocq.nix { inherit pkgs makeDuneDevShell; })
            rocq
            rocq-native
            ;

          bootstrap-check =
            let
              # Older nixpkgs needed only to source OCaml 4.02.
              pkgs_4_02 = import (builtins.fetchTree {
                type = "github";
                owner = "nixos";
                repo = "nixpkgs";
                rev = "7f50d4b33363d3948543f6a02b90a2c66852a453";
              }) { inherit (pkgs.stdenv.hostPlatform) system; };
            in
            pkgs.mkShell {
              inherit INSIDE_NIX;
              buildInputs = [
                pkgs.gnumake
                pkgs_4_02.ocaml-ng.ocamlPackages_4_02.ocaml
              ];
              meta.description = ''
                Provides a minimal shell environment with OCaml 4.02 in order
                to test the bootstrapping script.
              '';
            };

          bootstrap-check_4_14 = pkgs.mkShell {
            inherit INSIDE_NIX;
            buildInputs = [
              pkgs.gnumake
              pkgs.ocaml-ng.ocamlPackages_4_14.ocaml
            ];
            meta.description = ''
              Provides a minimal shell environment with OCaml 4.14 in order
              to test the bootstrapping script.
            '';
          };

          bootstrap-check-trunk =
            let
              ocaml =
                (pkgs.ocaml-ng.ocamlPackages_trunk.ocaml.override {
                  flambdaSupport = false;
                }).overrideAttrs
                  { src = ocaml-trunk; };
            in
            pkgs.mkShell {
              inherit INSIDE_NIX;
              buildInputs = [
                pkgs.gnumake
                ocaml
              ];
              meta.description = ''
                Provides a minimal shell environment with OCaml trunk in order
                to test the bootstrapping script.
              '';
            };

          inherit
            (import ./nix/devShells/ox.nix {
              inherit
                pkgs
                makeDuneDevShell
                sourceDune
                ;
            })
            ox-minimal
            ox-minimal-trunk
            ox
            ;

          microbench = makeDuneDevShell {
            includeTestDeps = false;
            extraBuildInputs = pkgs: [
              pkgs.ocamlPackages.core_bench
              pkgs.ocamlPackages.csexp
              pkgs.ocamlPackages.pp
            ];
            meta.description = ''
              Provides a minimal shell environment that can build the
              microbenchmarks.
            '';
          };

          scope = makeDuneDevShell {
            extraOCamlOverlays = [
              (oself: osuper: with oself; {
                dune_3 = osuper.dune_3.overrideAttrs { inherit (sourceDune) src; };
                fs-io = buildDunePackage {
                  pname = "fs-io";
                  inherit (dune_3) src version;
                };
                top-closure = buildDunePackage {
                  pname = "top-closure";
                  inherit (dune_3) src version;
                };
                stdune = osuper.stdune.overrideAttrs (old: {
                  propagatedBuildInputs = old.propagatedBuildInputs ++ [
                    pp
                    fs-io
                    top-closure
                  ];
                });
              })
            ];
            meta.description = ''
              Build the OCaml package set with Dune from this checkout.
            '';
          };
          default = makeDuneDevShell defaultShell;
          fp = makeDuneDevShellWith (pkgsFor pkgs.stdenv.hostPlatform.system true) (
            defaultShell
            // {
              meta.description = "The default development shell with OCaml frame pointers enabled.";
            }
          );
        }
        # One shell per test shard, e.g. `.#melange` for `make test-melange`.
        // pkgs.lib.genAttrs shardNames (
          shard:
          makeDuneDevShell {
            shards = [ shard ];
            meta.description = ''
              Provides the shell environment of `core` plus the tools that
              the ${shard} tests need (`make test-${shard}`).
            '';
          }
        )
      );
    };
}
