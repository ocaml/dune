# OxCaml package set — builds packages from the oxcaml opam repository.
{
  pkgs,
  oxcamlOpamRepo,
  odocPin,
}:

oself: osuper:
let
  inherit (pkgs) lib;
  packagesDir = "${oxcamlOpamRepo}/packages";
  readPackage = import ./ox-opam.nix { inherit pkgs packagesDir; };
  names = builtins.attrNames (builtins.readDir packagesDir);
  virtualPackages = [
    "ocaml"
    "dune"
    "ocaml-variants"
    "ocaml-options-vanilla"
    "ocaml-base-compiler"
    "base-unix"
    "base-bigarray"
    "base-threads"
    "base-domains"
    "base-nnp"
  ]
  ++ builtins.filter (lib.hasPrefix "conf-") names;
  nonDunePackages = [
    "ocamlbuild"
    "ocamlfind"
    "topkg"
    "uutf"
    "zarith"
  ];
  excluded = virtualPackages ++ [
    "mdx"
    "odoc"
    "odoc-parser"
  ];
  nixName = name: if name == "ocamlfind" then "findlib" else name;
  resolve =
    deps:
    builtins.filter (dep: dep != null) (
      map (name: oself.${nixName name} or null) (lib.subtractLists virtualPackages deps)
    );

  extraBuildTools = {
    # The opam dependency on menhir lacks the {build} filter.
    js_of_ocaml-compiler = [ oself.menhir ];
    # conf-binaryen is virtual, but building the runtime needs wasm-merge.
    wasm_of_ocaml-compiler = [ pkgs.binaryen ];
  };

  package =
    name:
    let
      opam = readPackage name;
    in
    if builtins.elem name nonDunePackages then
      # Keep the nixpkgs build recipe, but use the OxCaml source and patches.
      osuper.${nixName name}.overrideAttrs (old: {
        src = if opam.src == null then throw "missing OxCaml source for ${name}" else opam.src;
        postUnpack = (old.postUnpack or "") + "\n" + opam.postUnpack;
        patches = (old.patches or [ ]) ++ opam.patches;
        doCheck = false;
      })
    else
      oself.buildDunePackage {
        pname = name;
        inherit (opam)
          version
          src
          patches
          postUnpack
          ;
        DUNE_ROOT = ".";
        nativeBuildInputs = resolve opam.buildDeps ++ (extraBuildTools.${name} or [ ]);
        propagatedBuildInputs = resolve opam.runtimeDeps;
        preBuild = ''
          patchShebangs .
        '';
        doCheck = false;
      };

  overlay = builtins.listToAttrs (
    map (name: lib.nameValuePair (nixName name) (package name)) (lib.subtractLists excluded names)
  );
in
overlay
// {
  # Use the upstream OxCaml port of odoc.
  odoc-parser = osuper.odoc-parser.overrideAttrs (_: {
    inherit (odocPin) version;
    src = pkgs.fetchFromGitHub {
      owner = "ocaml";
      repo = "odoc";
      inherit (odocPin) rev;
      hash = odocPin.narHash;
    };
  });
  odoc = osuper.odoc.overrideAttrs (old: {
    postPatch =
      (old.postPatch or "")
      + "\n"
      + ''
        while IFS= read -r -d "" file; do
          substituteInPlace "$file" \
            --replace-fail "%%VERSION%%" "${odocPin.version}"
        done < <(grep -rlZ '%%VERSION%%' src test)
      '';
  });
}
