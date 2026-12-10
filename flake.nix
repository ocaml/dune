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

      packages = forAllSystems (
        pkgs:
        let
          ocamlTrunkPackages = pkgs.ocaml-ng.ocamlPackages_trunk.overrideScope (
            _oself: osuper: {
              ocaml =
                (osuper.ocaml.override {
                  flambdaSupport = false;
                }).overrideAttrs
                  (_: {
                    src = ocaml-trunk;
                  });
            }
          );
          trunkPkgs = pkgs // {
            ocamlPackages = ocamlTrunkPackages;
          };
          dune-package = import ./nix/dune-package.nix {
            inherit nixpkgs pkgs;
            src = ./.;
          };
          dune-trunk-package = import ./nix/dune-package.nix {
            inherit nixpkgs;
            pkgs = trunkPkgs;
            src = ./.;
          };
        in
        rec {
          inherit (dune-package)
            default
            musl-static
            windows-static
            ;
          dune = default;
          dune-trunk = dune-trunk-package.default;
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
          testBuildInputs =
            with pkgs;
            [
              jq
              ripgrep
              shellcheck
              mercurial
              unzip
              coreutils
              bashInteractive
              curl
              git
              binaryen
              procps
              which
            ]
            ++ lib.optionals (lib.meta.availableOn stdenv.hostPlatform fish) [
              # Fish is not installed on CI runners, and its completion backend
              # is maintained in Dune rather than generated by Cmdliner.
              fish
            ]
            ++ lib.optionals stdenv.hostPlatform.isLinux [ strace ]
            ++ lib.optionals stdenv.hostPlatform.isDarwin [
              # completion/zsh.t tests Dune's zsh completion, not Apple's zsh,
              # so take zsh from nixpkgs rather than the host's /bin/zsh.
              # Darwin only to keep the Linux shells (and their caches)
              # unchanged.
              zsh
            ];
          testNativeBuildInputs =
            ocamlformat: pkgs:
            with pkgs;
            [
              nodejs-slim
              pkg-config
              opam
              ocamlformat
            ]
            ++ lib.optionals stdenv.hostPlatform.isLinux [ bubblewrap ]
            ++ lib.optionals stdenv.hostPlatform.isDarwin [
              # Apple tools that the tests need and that nixpkgs cannot
              # provide. `nix develop -i` drops /usr/bin from PATH, so link
              # exactly these from the host and nothing else:
              # - sandbox-exec: sandbox-actions/{with-sandbox-exec,shared-cache}.t
              # - codesign: artifact-signing tests use Apple's signer, which
              #   the opam CI and users have, rather than sigtool's
              #   reimplementation. This comes before the dev shell's sigtool
              #   in PATH, so it shadows sigtool's codesign.
              (runCommandLocal "macos-test-system-tools" { } ''
                mkdir -p $out/bin
                ln -s /usr/bin/sandbox-exec /usr/bin/codesign $out/bin/
              '')
            ];

          docInputs = with pkgs.python3.pkgs; [
            sphinx-autobuild
            furo
            sphinx-copybutton
            sphinx-design
            myst-parser
          ];
          sourceDune = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
          makeDuneDevShellWith =
            pkgs:
            import ./nix/dev-shell.nix {
              inherit
                pkgs
                INSIDE_NIX
                testBuildInputs
                docInputs
                sourceDune
                ;
              testNativeBuildInputs = testNativeBuildInputs pkgs.ocamlPackages.${ocamlformatAttr};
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
                js_of_ocaml
                js_of_ocaml-compiler
                ocaml-lsp
                melange
                utop
                wasm_of_ocaml-compiler
              ]);
            meta.description = "The development shell for building and testing Dune.";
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
              spawn
              uutf
              findlib
            ];
            meta.description = ''
              Provides a shell environment suitable for formatting the Dune
              codebase source code (e.g. with `make fmt`).
            '';
          };

          slim = makeDuneDevShell {
            meta.description = ''
              Provides a minimal shell environment built purely from nixpkgs
              that can run the testsuite (except the melange tests).
            '';
          };
          slim-melange = makeDuneDevShell {
            extraBuildInputs = pkgs: [
              pkgs.ocamlPackages.melange
            ];
            meta.description = ''
              Provides a minimal shell environment built purely from nixpkgs
              that can run the test suite
            '';
          };
          slim-opam =
            with pkgs;
            mkShell {
              inherit INSIDE_NIX;
              nativeBuildInputs = lib.remove ocamlformat (testNativeBuildInputs ocamlformat pkgs);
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
            extraBuildInputs = pkgs: [
              pkgs.ocamlPackages.core_bench
            ];
            meta.description = ''
              Provides a minimal shell environment that can build the
              microbenchmarks.
            '';
          };

          scope = makeDuneDevShell {
            duneFromScope = true;
            meta.description = ''
              Provides a minimal shell environment built purely from nixpkgs
              that replaces the Dune executable in the `ocamlPackages` scope by
              the Dune binary built by from the repo.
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
      );
    };
}
