# Returns the `makeDuneDevShell` helper, parameterised by the inputs that
# vary per evaluation system. The helper itself takes per-shell options and
# returns a `pkgs.mkShell` derivation.
{
  pkgs,
  INSIDE_NIX,
  ocamlformat,
  shardNames,
}:
{
  extraBuildInputs ? (pkgs: [ ]),
  meta ? null,
  includeTestDeps ? true,
  # The shards (see nix/test-deps.nix) whose packages to add to those of the
  # core tests.
  shards ? shardNames,
  # Apply overlays to the OCaml package set in order.
  extraOCamlOverlays ? [ ],
}:
let
  pkgs' =
    if extraOCamlOverlays == [ ] then
      pkgs
    else
      pkgs.extend (
        _: prev: {
          ocamlPackages = builtins.foldl' (
            scope: overlay: scope.overrideScope overlay
          ) prev.ocamlPackages extraOCamlOverlays;
        }
      );

  hasOcamlOverride = pkgs'.ocamlPackages.ocaml != pkgs.ocamlPackages.ocaml;
  inherit (pkgs') writeScriptBin stdenv;

  duneScript = writeScriptBin "dune" ''
    #!${stdenv.shell}
    "$DUNE_SOURCE_ROOT"/_boot/dune.exe "$@"
  '';

  testDeps = import ./test-deps.nix {
    pkgs = pkgs';
    inherit ocamlformat;
  };

  baseInputs = if includeTestDeps then testDeps.core.nativeBuildInputs else [ ];

  # Shards can share packages, e.g. nodejs-slim.
  ocamlLibs = pkgs'.lib.unique (
    testDeps.core.ocamlLibs ++ builtins.concatMap (shard: testDeps.shards.${shard}) shards
  );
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
    pkgs'.lib.optionals includeTestDeps (testDeps.core.buildInputs ++ ocamlLibs)
    ++ (extraBuildInputs pkgs')
    ++ (if hasOcamlOverride then [ pkgs'.ocamlPackages.findlib ] else [ ]);
  inherit INSIDE_NIX;
  dontDetectOcamlConflicts = hasOcamlOverride;
}
