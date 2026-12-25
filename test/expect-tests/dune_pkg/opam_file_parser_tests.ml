open Stdune
module Parser = Dune_pkg.Opam_file_parser

let old_parse_opam ~filename contents =
  let fn = OpamFilename.raw filename in
  let pos = OpamTypesBase.pos_file fn in
  let syntax = OpamFile.Syntax.of_string (OpamFile.make fn) contents in
  OpamPp.parse OpamFile.OPAM.pp_raw_fields ~pos syntax.file_contents
;;

let has_escaped_eol_indent s =
  let len = String.length s in
  let rec loop i =
    if i + 2 >= len
    then false
    else if s.[i] = '\\'
    then (
      let j =
        if s.[i + 1] = '\n'
        then i + 2
        else if s.[i + 1] = '\r' && i + 2 < len && s.[i + 2] = '\n'
        then i + 3
        else -1
      in
      if j >= 0 && j < len && (s.[j] = ' ' || s.[j] = '\t') then true else loop (i + 1))
    else loop (i + 1)
  in
  loop 0
;;

let check_opam_equiv name contents =
  let filename = Printf.sprintf "/%s.opam" name in
  let old_ast = OpamParser.FullPos.string contents filename in
  let new_ast = Parser.parse ~filename contents in
  if has_escaped_eol_indent contents
  then
    assert (
      String.equal
        (OpamPrinter.FullPos.opamfile old_ast)
        (OpamPrinter.FullPos.opamfile new_ast))
  else assert (Stdlib.( = ) old_ast new_ast);
  let old_opam = old_parse_opam ~filename contents in
  let new_opam = Parser.parse_opam_file ~contents ~filename in
  assert (OpamFile.OPAM.equal old_opam new_opam);
  Printf.printf "%s: ok\n" name
;;

let%expect_test "representative opam-repository files match OpamBaseParser and OpamPp" =
  (* 1. Standard dune package with formulas, filters, triple-quoted description, url, x-field *)
  check_opam_equiv
    "standard-dune-package"
    {|opam-version: "2.0"
synopsis: "Fast, portable, and opinionated build system"
description: """
Dune is a build system for OCaml projects.
It supports "quoted" text and multiple lines.
"""
maintainer: ["Jane Street Group, LLC <opensource@janestreet.com>"]
authors: ["Jane Street Group, LLC"]
license: "MIT"
homepage: "https://github.com/ocaml/dune"
doc: "https://dune.readthedocs.io/"
bug-reports: "https://github.com/ocaml/dune/issues"
depends: [
  "ocaml" {>= "4.14.0" & < "5.4"}
  "dune" {>= "3.0" & build}
  "alcotest" {with-test & >= "1.5.0"}
  "odoc" {with-doc}
  ("foo" {= version} | "bar" {!= "0.1" & !with-test})
]
depopts: [
  "lwt" {>= "5.0"}
  "async"
]
conflicts: [
  "jbuilder" {= "transition"}
  "merlin" {< "3.4.0"}
]
available: arch != "arm32" & (os = "linux" | os = "macos")
build: [
  ["dune" "subst"] {dev}
  [
    "dune"
    "build"
    "-p"
    name
    "-j"
    jobs
    "@install"
    "@runtest" {with-test}
    "@doc" {with-doc}
  ]
]
dev-repo: "git+https://github.com/ocaml/dune.git"
x-maintenance-intent: ["(latest)"]
url {
  src: "https://github.com/ocaml/dune/releases/download/3.16.0/dune-3.16.0.tbz"
  checksum: [
    "sha256=e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    "md5=d41d8cd98f00b204e9800998ecf8427e"
  ]
}
|};
  (* 2. Multiple extra-source sections (sorted), patches, substs, depexts v2, setenv/build-env,
        pin-depends, extra-files, flags + flags in tags, features, messages, libraries/syntax *)
  check_opam_equiv
    "all-fields-and-sections"
    {|# Leading line comment
(* Nested (* block *) comment *)
opam-version: "2.0"
name: "kitchen-sink"
version: "  1.2.3~beta+1  "
maintainer: "dev@example.com"
authors: ["Alice" "Bob"]
license: ["MIT" "Apache-2.0"]
tags: ["org:ocaml" "flags:plugin" "flags:avoid-version"]
flags: [compiler conf light-uninstall]
conflict-class: ["c-lib"]
setenv: [
  [FOO = "1"]
  [BAR += "2"]
  [BAZ =+ "3"]
  [QUX =+= "4"]
  [A := "5"]
  [B =: "6"]
]
build-env: [
  [CC = "gcc"]
]
substs: ["config.in"]
patches: [
  "fix-win.patch" {os = "win32"}
  "always.patch"
]
features: [
  ssl {"ssl" {>= "0.5"} "ca-certs"} {"Enable TLS support"}
]
messages: [
  "Notice" {os = "linux"}
]
post-messages: [
  "Done!" {success}
]
depexts: [
  ["libssl-dev" "pkg-config"] {os-family = "debian"}
  ["openssl"] {os = "macos" & os-distribution = "homebrew"}
]
libraries: ["ks.core" {true}]
syntax: ["ks.syntax"]
pin-depends: [
  ["foo.1.0" "git+https://example.com/foo.git#main"]
]
extra-files: [
  ["fix-win.patch" "md5=d41d8cd98f00b204e9800998ecf8427e"]
]
install: [make "install"]
remove: [["rm" "-f" "%{bin}%/ks"]]
run-test: [["dune" "runtest" "-p" name]]
url {
  archive: "http://example.com/ks.tar.gz"
  mirrors: ["https://mirror.example.com/ks.tar.gz"]
  checksum: "sha512=cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e"
}
extra-source "z.patch" {
  src: "https://example.com/z.patch"
  checksum: "md5=d41d8cd98f00b204e9800998ecf8427e"
}
extra-source "a.patch" {
  src: "https://example.com/a.patch"
  checksum: "md5=d41d8cd98f00b204e9800998ecf8427e"
}
|};
  (* 3. Depexts v1 fallback (as seen in re2.v0.13.0 in opam-repository) and opam 1.2 compat *)
  check_opam_equiv
    "depexts-v1-and-compat"
    {|opam-version: "1.2"
author: "Legacy Author"
descr: "Legacy synopsis\n\nLegacy body"
depexts: [
  [ ["fedora"] ["gcc-c++"] ]
  [ ["oraclelinux"] ["gcc-c++"] ]
]
build-test: [["make" "test"]]
build-doc: [["make" "doc"]]
configure-style: "oasis"
extra-sources: [
  ["https://example.com/extra.tar.gz" {"custom.tar.gz"} "md5=d41d8cd98f00b204e9800998ecf8427e"]
]
dev-repo: "https://github.com/example/repo.git"
|};
  (* 4. String escapes, CRLF, line continuations, operators (~, ?, !), x-subpath, x-locked *)
  check_opam_equiv
    "escapes-and-extensions"
    ("opam-version: \"2.0\"\r\n"
     ^ "synopsis: \"line1\\\r\n  line2 \\n\\t\\r\\b\\\"\\\\\\'\\ \\065\\x42\"\r\n"
     ^ "depends: [\"a\" {~ \"1.0\" & ?foo:installed & !(>= \"2.0\")}]\r\n"
     ^ "x-subpath: \"sub/dir\"\r\n"
     ^ "x-locked: \"locked\"\r\n"
     ^ "url {\r\n  src: \"https://example.com/pkg.tar.gz\"\r\n}\r\n");
  [%expect
    {|
    standard-dune-package: ok
    all-fields-and-sections: ok
    depexts-v1-and-compat: ok
    escapes-and-extensions: ok
    |}]
;;

let%expect_test "parse_value equivalence" =
  let cases =
    [ {|true|}
    ; {|false|}
    ; {|-1_024|}
    ; {|"hello\nworld"|}
    ; {|a & b | c & !d { e = f }|}
    ; {|[ "foo" {>= "1.0" & with-test} ("a" | "b") ]|}
    ; {|FOO =+= "bar"|}
    ; {|! ? a { b } { c }|}
    ]
  in
  List.iter cases ~f:(fun s ->
    let old_v = OpamParser.FullPos.value_from_string s "<val>" in
    let new_v = Parser.parse_value ~filename:"<val>" s in
    assert (Stdlib.( = ) old_v new_v));
  Printf.printf "parse_value: %d/%d ok\n" (List.length cases) (List.length cases);
  [%expect {| parse_value: 8/8 ok |}]
;;

let%expect_test "opam-version rules and error cases" =
  let check_parse_error label s =
    match Parser.parse ~filename:"err.opam" s with
    | _ -> Printf.printf "%s: UNEXPECTED OK\n" label
    | exception Parser.Parse_error (_, msg) -> Printf.printf "%s: %s\n" label msg
  in
  check_parse_error
    "dup-2.1"
    {|opam-version: "2.1"
opam-version: "2.1"|};
  check_parse_error
    "late-2.1"
    {|name: "foo"
opam-version: "2.1"|};
  check_parse_error "unterminated-string" {|name: "abc|};
  check_parse_error "unterminated-comment" {|(* nested (* comment *)|};
  check_parse_error "bad-escape" {|name: "\z"|};
  check_parse_error "bad-envop" {|setenv: [[A =:= "1"]]|};
  (* Sentinel recovery for opam-version > 2.1 *)
  let sentinel =
    Parser.parse
      ~filename:"v22.opam"
      {|opam-version: "2.2"
@@@|}
  in
  Printf.printf "sentinel items: %d\n" (List.length sentinel.file_contents);
  (* Reject opam-version > 2.0 in OpamFile.OPAM.t parser *)
  (match
     Parser.parse_opam_file ~contents:{|opam-version: "2.1"|} ~filename:"/v21.opam"
   with
   | _ -> Printf.printf "v2.1 opam: UNEXPECTED OK\n"
   | exception OpamPp.Bad_version (_, msg) -> Printf.printf "v2.1 opam: %s\n" msg);
  (* Reject url.subpath on opam-version 2.0 *)
  (match
     Parser.parse_opam_file
       ~contents:
         {|opam-version: "2.0"
url {
  src: "https://example.com/a.tar.gz"
  subpath: "foo"
}|}
       ~filename:"/subpath.opam"
   with
   | _ -> Printf.printf "url.subpath 2.0: UNEXPECTED OK\n"
   | exception OpamPp.Bad_format (_, msg) -> Printf.printf "url.subpath 2.0: %s\n" msg);
  [%expect
    {|
    dup-2.1: opam-version cannot be repeated
    late-2.1: opam-version must be the first non-comment line
    unterminated-string: unterminated string
    unterminated-comment: unterminated comment
    bad-escape: illegal escape sequence
    bad-envop: "=:=" is not a valid environment update operator
    sentinel items: 2
    v2.1 opam: unsupported or missing file format version; should be 2.0 or older
    url.subpath 2.0: The url.subpath field is not allowed in files with `opam-version` <= 2.0
    |}]
;;
