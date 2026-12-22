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
  packageOverrides =
    oself: osuper:
    packageSet oself osuper
    // {
      ocaml =
        if compilerTag != release.tag then
          throw "oxcaml-opam-repository expects tag '${compilerTag}' but the compiler pin targets '${release.tag}'"
        else
          (compiler "${release.rev}?narHash=${lib.escapeURL release.narHash}").overrideAttrs {
            NIX_CFLAGS_COMPILE = "-std=gnu17";
          };
    };

  duneVersion =
    let
      versionLine =
        pkgs.lib.findFirst (line: pkgs.lib.strings.hasPrefix "  let latest = " line)
          (throw "could not determine the Dune version")
          (pkgs.lib.strings.splitString "\n" (builtins.readFile ../../otherlibs/dune-rpc/types.ml));
      match = builtins.match "  let latest = ([0-9]+), ([0-9]+)" versionLine;
    in
    if match == null then
      throw "could not parse the Dune version from '${versionLine}'"
    else
      "${builtins.elemAt match 0}.${builtins.elemAt match 1}.0";
  sourceDuneForOx = sourceDune.overrideAttrs (old: {
    __intentionallyOverridingVersion = true;
    version = duneVersion;
    postPatch = (old.postPatch or "") + ''
      sed -i '/^(name dune)$/i(version ${duneVersion})' dune-project
    '';
  });
in
{
  ox-minimal = makeDuneDevShell {
    includeTestDeps = false;
    inherit packageOverrides;
    meta.description = ''
      Provides a minimal shell environment with OxCaml in order to
      run the OxCaml tests.
    '';
  };

  # The trunk smoke test needs --impure because main is a moving ref.
  ox-minimal-trunk = makeDuneDevShell {
    includeTestDeps = false;
    packageOverrides =
      oself: osuper:
      packageSet oself osuper
      // {
        ocaml = (compiler "main").overrideAttrs (old: {
          CFLAGS = (old.CFLAGS or "") + " -std=gnu17";
          nativeBuildInputs = [
            sourceDuneForOx
          ]
          ++ builtins.filter (input: pkgs.lib.getName input != "dune") old.nativeBuildInputs;
          postFixup = ''
            remove-references-to -t ${sourceDuneForOx} $out/lib/ocaml/Makefile.config
          '';
        });
      };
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
    inherit packageOverrides;
    meta.description = ''
      Provides a full shell environment with the OxCaml compiler to
      develop with Dune.
    '';
  };
}
