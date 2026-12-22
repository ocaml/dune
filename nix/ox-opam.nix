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
