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
    inherit pkgs oxcamlOpamRepo;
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
  overlays = ocaml: [
    packageSet
    (_: prev: {
      inherit ocaml;
      cppo = prev.cppo.overrideAttrs { doCheck = false; };
      gen = prev.gen.overrideAttrs { doCheck = false; };
      stdlib-shims = prev.stdlib-shims.overrideAttrs { doCheck = false; };
    })
  ];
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
    # OxCaml's expected test outputs are for Dune 3.23, before %{deps} and
    # similar expanded to paths starting with ./ (#15156).
    postPatch = (old.postPatch or "") + ''
      sed -i 's|^File "\([^./]\)|File "./\1|' oxcaml/tests/simd/errors/*.expected
      sed -i 's|^\([^ ./]\)|./\1|' oxcaml/tests/backend/probes/test_ocamldep.expected
      sed -i 's| at t3\.ml:| at ./t3.ml:|' oxcaml/tests/backend/probes/t3.expected
      # Fails on machines without AVX-512, which some CI runners lack.
      rm -f testsuite/tests/typing-layouts-box/primitive_errors.ml
    '';
    postFixup = ''
      remove-references-to -t ${sourceDuneForOx} $out/lib/ocaml/Makefile.config
    '';
  });

  minimalShell =
    ocaml: description:
    makeDuneDevShell {
      includeTestDeps = false;
      extraOCamlOverlays = overlays ocaml;
      meta = { inherit description; };
    };
in
{
  ox-minimal = minimalShell pinnedCompiler "Minimal shell with the pinned OxCaml compiler.";
  ox-minimal-trunk = minimalShell trunkCompiler "Minimal shell with the OxCaml trunk compiler.";

  ox = makeDuneDevShell {
    includeTestDeps = false;
    extraOCamlOverlays = overlays pinnedCompiler;
    extraBuildInputs =
      pkgs:
      (with pkgs; [
        binaryen
        jq
        nodejs-slim
        tree
      ])
      ++ (with pkgs.ocamlPackages; [
        csexp
        pp
        ppx_expect
        ppx_optcomp
        re
        js_of_ocaml-compiler
        wasm_of_ocaml-compiler
        menhir
        odoc
        ppx_inline_test
      ]);
    meta.description = "Run the OxCaml tests with make test-ox.";
  };
}
