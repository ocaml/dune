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

  readPackage = name:
    let
      packageDir = "${packagesDir}/${name}";
      versions = builtins.filter (lib.hasPrefix "${name}.") (builtins.attrNames (builtins.readDir packageDir));
      newestFirst = lib.reverseList (builtins.sort lib.versionOlder versions);
      preferred = version:
        !lib.hasInfix "flags: avoid-version" (builtins.readFile "${packageDir}/${version}/opam");
      selected = lib.findFirst preferred (builtins.head newestFirst) newestFirst;
      dir = "${packageDir}/${selected}";
      contents = builtins.readFile "${dir}/opam";
      lines = map lib.trim (lib.splitString "\n" contents);

      extractQuoted =
        line:
        if line == null then null else
        let
          parts = builtins.match ''[^"]*"([^"\\]+)".*'' line;
        in
        if parts == null then
          throw "unsupported quoted opam string: ${line}"
        else
          builtins.head parts;

      extractBlock =
        startMarker:
        let
          start = lib.lists.findFirstIndex (lib.hasInfix startMarker) null lines;
          rest = lib.drop (start + 1) lines;
          closes = line: lib.hasPrefix "]" line || lib.hasPrefix "}" line;
        in
        if start == null then [ ] else
        lib.take (lib.lists.findFirstIndex closes (builtins.length rest) rest) rest;

      subpath = extractQuoted (lib.findFirst (lib.hasPrefix "x-subpath:") null lines);

      patches =
        let
          quoted =
            ''"""([^"\\]|\\.|"([^"\\]|\\.)|""([^"\\]|\\.))*"""''
            + ''|"([^"\\]|\\.)*"'';
          tokens = builtins.filter (token: !lib.hasPrefix "#" token) (
            map builtins.head (builtins.filter builtins.isList (
              builtins.split
                ("(" + quoted + "|#[^\n]*|\\(\\*|[a-zA-Z0-9_+.-]+|[^[:space:]])")
                contents
            ))
          );
          find = depth: remaining:
            if remaining == [] then [] else
            let
              token = builtins.head remaining;
              rest = builtins.tail remaining;
            in
            if depth == 0 && token == "patches" && rest != [] && builtins.head rest == ":" then
              readPatches (builtins.tail rest)
            else if builtins.elem token [ "[" "{" ] then find (depth + 1) rest
            else if builtins.elem token [ "]" "}" ] then find (depth - 1) rest
            else find depth rest;
          readPatches = value:
            let
              rest = builtins.tail value;
              end = lib.lists.findFirstIndex (t: t == "]") null rest;
            in
            if value == [] then throw "missing opam patches value in ${dir}"
            else if builtins.head value == "[" then
              if end == null then throw "unterminated opam patches list in ${dir}"
              else lib.take end rest
            else if rest != [] && builtins.head rest == "{" then
              throw "unsupported patch filter in ${dir}"
            else [ (builtins.head value) ];
          patch = token:
            let match = builtins.match ''"([^"\\]+)"'' token; in
            if match == null then throw "unsupported opam patch token ${token} in ${dir}"
            else "${dir}/files/${builtins.head match}";
        in
        if builtins.elem "(*" tokens then
          throw "block comments are unsupported in opam metadata"
        else if builtins.elem "\"" tokens then
          throw "unsupported quoted opam string"
        else
          map patch (find 0 tokens);

      src =
        let
          urlBlock = extractBlock "url {";
          urlLine = lib.findFirst (l: lib.hasInfix "https://" l || lib.hasInfix "http://" l) null urlBlock;
          url = extractQuoted urlLine;
          checksum = algorithm:
            let
              prefix = "${algorithm}=";
              value = extractQuoted (lib.findFirst (lib.hasInfix prefix) null urlBlock);
            in
            if value == null then null else "${algorithm}:${lib.removePrefix prefix value}";
          hash = lib.findFirst (h: h != null) null (map checksum [ "sha256" "sha512" ]);
        in
        if url != null && hash != null then pkgs.fetchurl { inherit url hash; } else null;

      required = line: builtins.match ".*with-(test|doc|dev-setup).*" line == null;
      buildOnly = line: builtins.match ''.*\{build[} &].*'' line != null;
      deps = builtins.partition buildOnly (builtins.filter required (extractBlock "depends:"));
      depNames = lines: builtins.concatMap (line:
        let match = builtins.match ''.*"([a-zA-Z0-9_-]+)".*'' line; in
        if match == null then [ ] else match
      ) lines;
    in
    {
      inherit src patches;
      buildDeps = depNames deps.right;
      runtimeDeps = depNames deps.wrong;
      version = lib.removePrefix "${name}." selected;
      postUnpack = lib.optionalString (subpath != null) ''
        sourceRoot="$sourceRoot"/${lib.escapeShellArg subpath}
      '';
    };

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
