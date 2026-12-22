{
  pkgs,
  makeDuneDevShell,
  sourceDune,
}:

let
  inherit (pkgs) lib;
  pins = builtins.fromJSON (builtins.readFile ../oxcaml.json);
  inherit (pins) release;
  oxcamlOpamRepo = builtins.fetchTree (
    {
      type = "github";
      owner = "oxcaml";
      repo = "opam-repository";
    }
    // pins.opamRepository
  );
  packageSet = import ../ox-package-set.nix {
    inherit pkgs lib oxcamlOpamRepo;
    odocPin = pins.odoc;
  };
  compilerOpam = builtins.readFile (
    "${oxcamlOpamRepo}/packages/oxcaml-compiler/oxcaml-compiler.${release.version}/opam"
  );
  compilerTag =
    let
      match = builtins.match ''.*archive/refs/tags/([^"]+)\.tar\.gz.*'' compilerOpam;
    in
    if match == null then
      throw "could not parse the OxCaml tag from the pinned opam package"
    else
      builtins.head match;
  compiler =
    ref:
    let
      flake = builtins.getFlake "github:oxcaml/oxcaml/${ref}";
    in
    flake.packages.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
      passthru = (old.passthru or { }) // pkgs.ocamlPackages.ocaml.passthru;
      meta = (old.meta or { }) // pkgs.ocamlPackages.ocaml.meta;
    });
  withCompiler =
    ocaml: oself: osuper:
    lib.mapAttrs (
      _: pkg:
      if lib.isDerivation pkg && pkg ? overrideAttrs then pkg.overrideAttrs { doCheck = false; } else pkg
    ) osuper
    // packageSet oself osuper
    // {
      inherit ocaml;
    };
  pinnedCompiler =
    if compilerTag != release.tag then
      throw "oxcaml-opam-repository expects tag '${compilerTag}' but the compiler pin targets '${release.tag}'"
    else
      (compiler "${release.rev}?narHash=${lib.escapeURL release.narHash}").overrideAttrs {
        NIX_CFLAGS_COMPILE = "-std=gnu17";
      };

  duneVersion =
    let
      types = builtins.readFile ../../otherlibs/dune-rpc/types.ml;
      version = builtins.match ".*\n  let latest = ([0-9]+), ([0-9]+)\n.*" types;
    in
    if version == null then
      throw "could not determine the Dune version from otherlibs/dune-rpc/types.ml"
    else
      lib.concatStringsSep "." (version ++ [ "0" ]);
  sourceDuneForOx = sourceDune.overrideAttrs (old: {
    __intentionallyOverridingVersion = true;
    version = duneVersion;
    postPatch = (old.postPatch or "") + ''
      sed -i '/^(name dune)$/i(version ${duneVersion})' dune-project
    '';
  });
  # The trunk smoke test needs --impure because main is a moving ref.
  trunkCompiler = (compiler "main").overrideAttrs (old: {
    CFLAGS = (old.CFLAGS or "") + " -std=gnu17";
    nativeBuildInputs = [
      sourceDuneForOx
    ]
    ++ builtins.filter (input: lib.getName input != "dune") old.nativeBuildInputs;
    postFixup = ''
      remove-references-to -t ${sourceDuneForOx} $out/lib/ocaml/Makefile.config
    '';
  });
in
{
  ox-minimal = makeDuneDevShell {
    includeTestDeps = false;
    extraOCamlOverlays = [ (withCompiler pinnedCompiler) ];
    meta.description = ''
      Provides a minimal shell environment with OxCaml in order to
      run the OxCaml tests.
    '';
  };

  ox-minimal-trunk = makeDuneDevShell {
    includeTestDeps = false;
    extraOCamlOverlays = [ (withCompiler trunkCompiler) ];
    meta.description = ''
      Like ox-minimal but with the OxCaml trunk compiler.
    '';
  };

  ox = makeDuneDevShell {
    excludeOcamlLibs = [
      "ppx_quick_test"
      "utop"
    ];
    shards = [
      "js"
      "wasm"
      "odoc"
      "menhir"
      "ctypes"
      "cinaps"
    ];
    extraBuildInputs = pkgs: [ pkgs.tree ];
    extraOCamlOverlays = [ (withCompiler pinnedCompiler) ];
    meta.description = ''
      Provides a full shell environment with the OxCaml compiler to
      develop with Dune.
    '';
  };
}
