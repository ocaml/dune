# The dune package, built from the source tree at `src`.
#
# Returns:
#   - `default`: native build
#   - `musl-static`: musl static build, for aarch64 on aarch64-linux and for
#     x86_64 elsewhere (nixpkgs' dune with the source tree's bootstrap invoked
#     under `--static`)
#   - `windows-static`: mingw static cross build (via `dune build -x windows`,
#     driven from the `dune-target.nix` derivation)
#   - `dune-static`: alias for `musl-static`
#   - `monitor`, `monitor-static`: `dune-monitor`, with the packages and the
#     dune of `default` and of `musl-static`
{
  nixpkgs,
  pkgs,
  src,
}:
let
  inherit (pkgs) lib;

  dune-source = lib.cleanSourceWith {
    inherit src;
    filter = pkgs.nix-gitignore.gitignoreFilterPure (_: _: true) [
      ".git"
      (src + "/.gitignore")
    ] src;
  };

  dune-build-files =
    let
      fs = lib.fileset;
    in
    fs.intersection (fs.fromSource dune-source) (
      fs.unions [
        (src + "/bin")
        (src + "/boot")
        (src + "/configure")
        (src + "/dune-project")
        (src + "/dune-file")
        (src + "/src")
        (src + "/plugin")
        (src + "/vendor")
        (src + "/otherlibs")
        (src + "/Makefile")
        (fs.fileFilter (file: file.hasExt "opam" || file.hasExt "template") src)
      ]
    );

  dune-build-source = lib.fileset.toSource {
    root = src;
    fileset = dune-build-files;
  };

  # Static musl build: nixpkgs' own dune, pointed at this source tree and
  # bootstrapped with `--static`. Matches the setup on `main`. The
  # `dune-target.nix` cross machinery is windows-only for now — once
  # `nix-overlays` applies its cross-overlay to `pkgsCross.musl64` (it
  # currently only applies the static-overlay) we can move this over too.
  dune-static-overlay = self: super: {
    ocamlPackages = super.ocaml-ng.ocamlPackages_5_5.overrideScope (
      oself: osuper: {
        ocaml = osuper.ocaml.override {
          flambdaSupport = false;
        };
        dune_3 = osuper.dune_3.overrideAttrs (a: {
          src = dune-source;
          preBuild = "ocaml boot/bootstrap.ml --static";
        });
      }
    );
  };

  # What nix-overlays does for `pkgsCross.musl64`. Its aarch64 set is no use
  # here: the `dune` in it is the native one, which is not static.
  pkgs-musl =
    let
      inherit (pkgs.stdenv.hostPlatform) system;
      target = if system == "aarch64-linux" then "aarch64-multiplatform-musl" else "musl64";
    in
    nixpkgs.inputs.nixpkgs.legacyPackages.${system}.pkgsCross.${target}.appendOverlays [
      (import "${nixpkgs}/overlay/overlay.nix")
      dune-static-overlay
      (import "${nixpkgs}/static")
    ];

  # Used by `windows-static`. The `dune_target` overlay is applied only to
  # the cross pkgs we're building against, so it never leaks into the dev
  # shells. We also widen `meta.platforms` on `ocaml` and on every
  # `buildDunePackage` derivation in that scope: nixpkgs' ocaml-side metadata
  # excludes mingw even though those packages build fine there, and widening
  # avoids the `NIXPKGS_ALLOW_UNSUPPORTED_SYSTEM=1` escape hatch at the call
  # site.
  duneFor =
    duneForBuild: crossPkgs:
    let
      withDuneTarget = crossPkgs.appendOverlays [
        (self: super: {
          ocamlPackages = super.ocamlPackages.overrideScope (
            oself: osuper: {
              # ocaml itself excludes mingw via `meta.platforms`. Widen it
              # so cross builds against this scope evaluate.
              ocaml = osuper.ocaml.overrideAttrs (o: {
                meta = (o.meta or { }) // {
                  platforms = lib.platforms.all;
                };
              });
              buildDunePackage =
                arg:
                let
                  widen =
                    a:
                    a
                    // {
                      meta = (a.meta or { }) // {
                        platforms = lib.platforms.all;
                      };
                    };
                in
                # nix-overlays' `buildDunePackage` accepts either an attrset
                # or a `final: attrset` function (see `cross/ocaml.nix`).
                osuper.buildDunePackage (if builtins.isFunction arg then final: widen (arg final) else widen arg);
            }
          );
        })
      ];
    in
    (withDuneTarget.ocamlPackages.dune_target.override {
      inherit duneForBuild;
    }).overrideAttrs
      {
        src = dune-source;
      };

  overrideOcaml =
    ocamlOverride: crossPkgs:
    crossPkgs.appendOverlays [
      (self: super: {
        ocamlPackages = super.ocamlPackages.overrideScope (
          oself: osuper: {
            ocaml = osuper.ocaml.override ocamlOverride;
          }
        );
      })
    ];

  # Only the executable: its libraries from this source tree are linked in.
  monitorFor =
    ocamlPackages:
    (ocamlPackages.overrideScope (
      oself: osuper: {
        # The macOS binary would link to the libev of the Nix store.
        lwt = osuper.lwt.overrideAttrs { LWT_DISCOVER_ARGUMENTS = "--use-libev false"; };
      }
    )).callPackage
      (
        {
          stdenv,
          dune_3,
          ocaml,
          findlib,
          csexp,
          lwd,
          lwt,
          nottui,
          notty-community,
          pp,
          re,
        }:
        stdenv.mkDerivation {
          pname = "dune-monitor";
          version = "3.x-n/a";
          src = dune-build-source;
          nativeBuildInputs = [
            ocaml
            findlib
            dune_3
          ];
          buildInputs = [
            csexp
            lwd
            lwt
            nottui
            notty-community
            pp
            re
          ];
          strictDeps = true;
          dontConfigure = true;
          buildPhase = ''
            runHook preBuild
            dune build --release -j $NIX_BUILD_CORES _build/install/default/bin/dune-monitor
            runHook postBuild
          '';
          installPhase = ''
            runHook preInstall
            install -D _build/install/default/bin/dune-monitor $out/bin/dune-monitor
            runHook postInstall
          '';
        }
      );
in
rec {
  # Built with plain nixpkgs, whose OCaml is in cache.nixos.org.
  default =
    with nixpkgs.inputs.nixpkgs.legacyPackages.${pkgs.stdenv.hostPlatform.system};
    stdenv.mkDerivation {
      pname = "dune";
      version = "3.x-n/a";
      src = dune-build-source;
      nativeBuildInputs = with ocamlPackages; [
        ocaml
      ];
      strictDeps = true;
      buildFlags = [ "release" ];
      dontAddPrefix = true;
      dontAddStaticConfigureFlags = true;
      configurePlatforms = [ ];
      installFlags = [
        "PREFIX=${placeholder "out"}"
        "LIBDIR=${placeholder "out"}/lib/ocaml/${ocamlPackages.ocaml.version}/site-lib"
      ];
    };

  musl-static = pkgs-musl.ocamlPackages.dune;

  monitor =
    monitorFor nixpkgs.inputs.nixpkgs.legacyPackages.${pkgs.stdenv.hostPlatform.system}.ocamlPackages
      { dune_3 = default; };

  monitor-static = (monitorFor pkgs-musl.ocamlPackages { }).overrideAttrs {
    OCAMLPARAM = "_,ccopt=-static";
  };

  # `framePointerSupport` is forced off because mingw can't build OCaml.
  # Use the bootstrapped Dune from this source tree so unreleased language
  # versions can be cross-compiled.
  windows-static = duneFor default (
    overrideOcaml { framePointerSupport = false; } pkgs.pkgsCross.mingwW64Static
  );
}
