# Build an ocamlPackages overlay from the OxCaml opam repository.
#
# - virtualPackages: provided externally (compiler, build system) — excluded from deps and builds
# - nonDunePackages: not built with dune — override nixpkgs with source+patches from the repo
# - skipPackages: use nixpkgs version as-is (not overridden)
{
  pkgs,
  lib,
  packagesDir,
  virtualPackages,
  nonDunePackages,
  skipPackages,
}:

let
  # --- Opam parsing ---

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
    startMarker: lines:
    let
      start = lib.lists.findFirstIndex (lib.hasInfix startMarker) null lines;
      rest = lib.drop (start + 1) lines;
      closes = line: lib.hasPrefix "]" line || lib.hasPrefix "}" line;
    in
    if start == null then [ ] else
    lib.take (lib.lists.findFirstIndex closes (builtins.length rest) rest) rest;

  readOpamLines =
    pkgName: version:
    map lib.trim (
      lib.splitString "\n"
        (builtins.readFile "${packagesDir}/${pkgName}/${version}/opam")
    );

  enterSubpath =
    pkgName: version:
    let
      line = lib.findFirst (lib.hasPrefix "x-subpath:") null (
        readOpamLines pkgName version
      );
      subpath = extractQuoted line;
    in
    lib.optionalString (subpath != null) ''
      sourceRoot="$sourceRoot"/${lib.escapeShellArg subpath}
    '';

  getPatches = pkgName: version:
    let
      contents = builtins.readFile "${packagesDir}/${pkgName}/${version}/opam";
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
        if remaining == [] then null else
        let
          token = builtins.head remaining;
          rest = builtins.tail remaining;
          nextDepth =
            if builtins.elem token [ "[" "{" ] then depth + 1
            else if builtins.elem token [ "]" "}" ] then depth - 1
            else depth;
        in
        if depth == 0 && token == "patches" && rest != []
          && builtins.head rest == ":" then
          builtins.tail rest
        else
          find nextDepth rest;
      collect = depth: remaining:
        if remaining == [] then throw "unterminated opam patches list" else
        let
          token = builtins.head remaining;
          rest = builtins.tail remaining;
        in
        if token == "{" then collect (depth + 1) rest
        else if token == "}" then
          if depth == 0 then throw "unexpected } in opam patches"
          else collect (depth - 1) rest
        else if depth > 0 then collect depth rest
        else if token == "]" then []
        else [ (extractQuoted token) ] ++ collect 0 rest;
      value = find 0 tokens;
      names =
        if value == null then []
        else if value == [] then throw "missing opam patches value"
        else if builtins.head value == "[" then
          collect 0 (builtins.tail value)
        else
          [ (extractQuoted (builtins.head value)) ];
    in
    if builtins.elem "(*" tokens then
      throw "block comments are unsupported in opam metadata"
    else if builtins.elem "\"" tokens then
      throw "unsupported quoted opam string"
    else
      map (name: "${packagesDir}/${pkgName}/${version}/files/${name}") names;

  getSource =
    pkgName: version:
    let
      urlBlock = extractBlock "url {" (readOpamLines pkgName version);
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

  parseDeps =
    pkgName: version:
    let
      depsBlock = extractBlock "depends:" (readOpamLines pkgName version);
      extractDepName = line:
        let m = builtins.match ''.*"([a-zA-Z0-9_-]+)".*'' line;
        in if m != null then builtins.head m else null;
      isDepLine = l:
        l != "" && l != "[" && l != "]"
        && !(lib.hasInfix "with-test" l)
        && !(lib.hasInfix "with-doc" l)
        && !(lib.hasInfix "with-dev-setup" l);
      isBuildDep = l:
        lib.hasInfix "{build}" l || lib.hasInfix "{build " l || lib.hasInfix "{build&" l;
      deps = builtins.partition isBuildDep (builtins.filter isDepLine depsBlock);
      names = lines: builtins.filter (x: x != null) (map extractDepName lines);
    in
    {
      buildDeps = names deps.right;
      runtimeDeps = names deps.wrong;
    };

  # --- Discovery ---

  discovered = builtins.listToAttrs (
    map (name:
      let
        versions = builtins.filter
          (version: lib.hasPrefix "${name}." version)
          (builtins.attrNames (builtins.readDir "${packagesDir}/${name}"));
        preferredVersions = builtins.filter
          (version:
            !lib.hasInfix "flags: avoid-version"
              (builtins.readFile "${packagesDir}/${name}/${version}/opam"))
          versions;
        selectableVersions =
          if preferredVersions == [ ] then versions else preferredVersions;
        sorted = builtins.sort
          (a: b: builtins.compareVersions a b < 0)
          selectableVersions;
      in
      { inherit name; value = lib.last sorted; }
    ) (builtins.attrNames (builtins.readDir packagesDir))
  );

  # --- Building ---

  nixAttrName = name: if name == "ocamlfind" then "findlib" else name;

  resolveDeps =
    oself: depNames:
    builtins.filter (d: d != null) (
      map (d: oself.${nixAttrName d} or null) (
        builtins.filter (d: !(builtins.elem d virtualPackages)) depNames
      )
    );

  mkPackage =
    oself: pkgName: versionDir:
    let
      src = getSource pkgName versionDir;
      patches = getPatches pkgName versionDir;
      deps = parseDeps pkgName versionDir;
    in
    oself.buildDunePackage {
      pname = pkgName;
      version = lib.removePrefix "${pkgName}." versionDir;
      inherit src patches;
      postUnpack = enterSubpath pkgName versionDir;
      DUNE_ROOT = ".";
      nativeBuildInputs = resolveDeps oself deps.buildDeps;
      propagatedBuildInputs = resolveDeps oself deps.runtimeDeps;
      preBuild = ''
        patchShebangs .
      '';
      doCheck = false;
    };

  applyNonDuneOverride =
    osuper: opamName:
    let
      ver = discovered.${opamName};
      existing = osuper.${nixAttrName opamName} or null;
      src = getSource opamName ver;
      patches = getPatches opamName ver;
    in
    if existing != null && lib.isDerivation existing then
      existing.overrideAttrs (old:
        { doCheck = false; }
        // (lib.optionalAttrs (src != null) {
          inherit src;
          postUnpack =
            (old.postUnpack or "") + "\n" + enterSubpath opamName ver;
        })
        // (lib.optionalAttrs (patches != [ ]) {
          patches = (old.patches or [ ]) ++ patches;
        })
      )
    else
      existing;

  excludedPackages = virtualPackages ++ nonDunePackages ++ skipPackages;

  dunePackageNames = builtins.filter
    (name: !(builtins.elem name excludedPackages))
    (builtins.attrNames (builtins.readDir packagesDir));

in
# The overlay: oself -> osuper -> { ... }
oself: osuper:
let
  autoBuilt = builtins.listToAttrs (
    map (name: {
      name = nixAttrName name;
      value = mkPackage oself name discovered.${name};
    }) dunePackageNames
  );

  nonDuneBuilt = builtins.listToAttrs (
    map (name: {
      name = nixAttrName name;
      value = applyNonDuneOverride osuper name;
    }) (builtins.filter (name: discovered ? ${name}) nonDunePackages)
  );
in
autoBuilt // nonDuneBuilt
