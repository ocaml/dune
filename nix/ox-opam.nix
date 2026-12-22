# Read the opam fields used to build one package from the OxCaml repository.
{ pkgs, packagesDir }:
name:
let
  inherit (pkgs) lib;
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
      map (file: "${dir}/files/${file}") names;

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

  dependencies =
    let
      depsBlock = extractBlock "depends:";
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
      names = deps: builtins.filter (x: x != null) (map extractDepName deps);
    in
    {
      buildDeps = names deps.right;
      runtimeDeps = names deps.wrong;
    };
in
{
  inherit src patches;
  inherit (dependencies) buildDeps runtimeDeps;
  version = lib.removePrefix "${name}." selected;
  postUnpack = lib.optionalString (subpath != null) ''
    sourceRoot="$sourceRoot"/${lib.escapeShellArg subpath}
  '';
}
