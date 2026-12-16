# Returns the `makeDuneDevShell` helper, parameterised by the inputs that
# vary per evaluation system. The helper itself takes per-shell options and
# returns a `pkgs.mkShell` derivation.
{
  pkgs,
  INSIDE_NIX,
  ocamlformat,
  sourceDune,
}:

let
  allShards = builtins.attrNames (import ./test-deps.nix { inherit pkgs ocamlformat; }).shards;
in
{
  extraBuildInputs ? (pkgs: [ ]),
  meta ? null,
  duneFromScope ? false,
  includeTestDeps ? true,
  # The shards (see nix/test-deps.nix) whose packages to add to those of the
  # core tests.
  shards ? allShards,
  excludeTestNativeBuildInputs ? [ ],
  excludeOcamlLibs ? [ ],
  packageOverrides ? (oself: osuper: { }),
  # Extra overlays to compose on top of `ocamlPackages` after the base
  # branch above. Each is an `oself: osuper: { ... }` overlay; they're
  # applied in list order via successive `overrideScope` calls.
  extraOCamlOverlays ? [ ],
}:
let
  hasOcamlOverride = (packageOverrides { } { ocaml = null; }) ? ocaml;

  pkgs'-base =
    if hasOcamlOverride then
      pkgs.extend (
        pself: psuper: {
          ocamlPackages = psuper.ocamlPackages.overrideScope (
            oself: osuper:
            (pkgs.lib.mapAttrs (
              name: pkg:
              if pkgs.lib.isDerivation pkg && pkg ? overrideAttrs then
                pkg.overrideAttrs (old: {
                  doCheck = false;
                })
              else
                pkg
            ) osuper)
            // (packageOverrides oself osuper)
          );
        }
      )
    else if duneFromScope then
      pkgs.extend (
        pself: psuper: {
          ocamlPackages = psuper.ocamlPackages.overrideScope (
            oself: osuper: with oself; {
              dune_3 = sourceDune;
              fs-io = buildDunePackage {
                pname = "fs-io";
                inherit (dune_3) src version;
              };
              top-closure = buildDunePackage {
                pname = "top-closure";
                inherit (dune_3) src version;
              };
              stdune = osuper.stdune.overrideAttrs (o: {
                propagatedBuildInputs = o.propagatedBuildInputs ++ [
                  pp
                  fs-io
                  top-closure
                ];
              });
            }
          );
        }
      )
    else
      pkgs;

  pkgs' =
    if extraOCamlOverlays == [ ] then
      pkgs'-base
    else
      pkgs'-base.extend (
        pself: psuper: {
          ocamlPackages = builtins.foldl' (
            acc: o: acc.overrideScope o
          ) psuper.ocamlPackages extraOCamlOverlays;
        }
      );

  inherit (pkgs') writeScriptBin stdenv;

  duneScript = writeScriptBin "dune" ''
    #!${stdenv.shell}
    "$DUNE_SOURCE_ROOT"/_boot/dune.exe "$@"
  '';

  testDeps = import ./test-deps.nix {
    pkgs = pkgs';
    inherit ocamlformat;
  };

  baseInputs =
    if includeTestDeps then
      builtins.filter (
        p: !builtins.elem (p.pname or p.name or "") excludeTestNativeBuildInputs
      ) testDeps.core.nativeBuildInputs
    else
      [ ];

  # Shards can share packages, e.g. nodejs-slim. Exclude before taking the
  # unique packages, which evaluates them.
  ocamlLibs =
    if includeTestDeps then
      pkgs'.lib.unique (
        builtins.filter (p: !builtins.elem (p.pname or p.name or "") excludeOcamlLibs) (
          testDeps.core.ocamlLibs ++ builtins.concatMap (shard: testDeps.shards.${shard}) shards
        )
      )
    else
      [ ];
in

pkgs'.mkShell {
  shellHook = ''
    export DUNE_SOURCE_ROOT=$PWD
    if [ -x "$DUNE_SOURCE_ROOT/_boot/dune.exe" ] \
      && _dune_completion=$("$DUNE_SOURCE_ROOT/_boot/dune.exe" completion bash 2>/dev/null); then
      eval "$_dune_completion"
    else
      echo "warning: dune bash completion not loaded (_boot/dune.exe missing or too old)." >&2
      echo "         run 'make bootstrap' inside this shell and reenter to enable it." >&2
    fi
    unset _dune_completion
  '';
  inherit meta;
  nativeBuildInputs =
    baseInputs
    ++ pkgs'.lib.optionals stdenv.hostPlatform.isDarwin [
      pkgs'.darwin.DarwinTools
      pkgs'.darwin.sigtool
    ]
    ++ [ duneScript ]
    ++ (if hasOcamlOverride then [ pkgs'.ocamlPackages.ocaml ] else [ ]);
  inputsFrom = if hasOcamlOverride then [ ] else [ pkgs'.ocamlPackages.dune_3 ];
  buildInputs =
    (if includeTestDeps then testDeps.core.buildInputs else [ ])
    ++ ocamlLibs
    ++ (extraBuildInputs pkgs')
    ++ (if hasOcamlOverride then [ pkgs'.ocamlPackages.findlib ] else [ ]);
  inherit INSIDE_NIX;
  dontDetectOcamlConflicts = hasOcamlOverride;
}
