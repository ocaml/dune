open Stdune
open Dune_pkg
module Parser = Dune_pkg.Opam_file_parser

let check_opam_file name contents =
  let filename = Printf.sprintf "/%s.opam" name in
  let ast = Parser.parse ~filename contents in
  let printed = Opam_printer.opamfile ast in
  ignore (Parser.parse ~filename printed);
  let opam = Parser.parse_opam_file ~contents ~filename in
  assert (List.is_empty (Opam_manifest.format_errors opam));
  let opam2 = Parser.parse_opam_file ~contents:printed ~filename in
  assert (List.is_empty (Opam_manifest.format_errors opam2));
  opam
;;

let%expect_test "representative opam-repository files parse accurately" =
  (* 1. Standard dune package with formulas, filters, triple-quoted description, url, x-field *)
  let opam =
    check_opam_file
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
|}
  in
  Printf.printf
    "standard: synopsis=%S deps=%s avail=%s url=%s checksums=%d\n"
    (Option.value (Opam_manifest.synopsis opam) ~default:"")
    (Opam_formula.string_of_formula
       (fun (n, _) -> Dune_lang.Package_name.to_string n)
       (Opam_manifest.depends opam))
    (Opam_filter.to_string (Opam_manifest.available opam))
    (Opam_manifest.url opam
     |> Option.map ~f:(fun u -> Opam_url.to_string (Opam_manifest.URL.url u))
     |> Option.value ~default:"")
    (Opam_manifest.url opam
     |> Option.map ~f:(fun u -> List.length (Opam_manifest.URL.checksum u))
     |> Option.value ~default:0);
  (* 2. Multiple extra-source sections (sorted), patches, substs, depexts v2, setenv/build-env,
        pin-depends, extra-files, flags + flags in tags, features, messages, libraries/syntax *)
  let opam =
    check_opam_file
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
  ["openssl"] {os = "macos"}
]
libraries: ["foo" "bar" {with-test}]
syntax: ["foo.syntax"]
pin-depends: [
  ["foo.1.0" "git+https://example.com/foo.git#main"]
]
extra-files: [
  ["fix-win.patch" "md5=d41d8cd98f00b204e9800998ecf8427e"]
]
run-test: [["dune" "runtest"]]
install: [["dune" "install"]]
remove: [["rm" "-rf" prefix]]
extra-source "z.tar.gz" {
  src: "https://example.com/z.tar.gz"
  mirrors: ["https://mirror.example.com/z.tar.gz"]
  checksum: "sha512=cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e"
}
extra-source "a.tar.gz" {
  archive: "http://example.com/a.tar.gz"
  checksum: "d41d8cd98f00b204e9800998ecf8427e"
}
|}
  in
  Printf.printf
    "kitchen-sink: pkg=%s flags=%d extra_sources=%s depexts=%d env=%d\n"
    (Opam_package.to_string (Opam_manifest.package opam))
    (List.length (Opam_manifest.flags opam))
    (Opam_manifest.extra_sources opam |> List.map ~f:fst |> String.concat ~sep:",")
    (List.length (Opam_manifest.depexts opam))
    (List.length (Opam_manifest.env opam));
  (* 3. Legacy opam 1.2 fields: ocaml-version, os, author, descr, depexts v1, build-test, build-doc *)
  let opam =
    check_opam_file
      "depexts-v1-and-compat"
      {|opam-version: "1.2"
author: "Legacy Author"
descr: "Legacy synopsis\n\nLegacy body line 1\nLegacy body line 2"
ocaml-version: [>= "4.08.0" & < "5.0.0"]
os: [! "win32"]
depexts: [
  [["debian"] ["libfoo-dev"]]
]
dev-repo: "https://github.com/example/legacy.git"
build-test: [["make" "test"]]
build-doc: [["make" "doc"]]
|}
  in
  Printf.printf
    "legacy: synopsis=%S avail=%s\n"
    (Option.value (Opam_manifest.synopsis opam) ~default:"")
    (Opam_filter.to_string (Opam_manifest.available opam));
  (* 4. Escapes, CRLF line endings, tilde relop, defined pfxop, x-subpath/x-locked *)
  let opam =
    check_opam_file
      "escapes-and-extensions"
      ("opam-version: \"2.0\"\r\n"
       ^ "synopsis: \"line1\\\r\n  line2 \\n\\t\\r\\b\\\"\\\\\\'\\ \\065\\x42\"\r\n"
       ^ "depends: [\"a\" {~ \"1.0\" & ?foo:installed & !(>= \"2.0\")}]\r\n"
       ^ "x-subpath: \"sub/dir\"\r\n"
       ^ "x-locked: \"locked\"\r\n"
       ^ "url {\r\n  src: \"https://example.com/pkg.tar.gz\"\r\n}\r\n")
  in
  Printf.printf
    "escapes: synopsis=%S subpath=%s avail=%s\n"
    (Option.value (Opam_manifest.synopsis opam) ~default:"")
    (Opam_manifest.url opam
     |> Option.bind ~f:Opam_manifest.URL.subpath
     |> Option.value ~default:"")
    (Opam_filter.to_string (Opam_manifest.available opam));
  [%expect
    {|
    standard: synopsis="Fast, portable, and opinionated build system" deps=ocaml & dune & alcotest & odoc & (foo | bar) avail=arch != "arm32" & (os = "linux" | os = "macos") url=https://github.com/ocaml/dune/releases/download/3.16.0/dune-3.16.0.tbz checksums=2
    kitchen-sink: pkg=kitchen-sink.1.2.3~beta+1 flags=5 extra_sources=a.tar.gz,z.tar.gz depexts=2 env=6
    legacy: synopsis="Legacy synopsis" avail=os != "win32" & ocaml-version >= "4.08.0" & ocaml-version < "5.0.0"
    escapes: synopsis="line1line2 \n\t\r\b\"\\' AB" subpath=sub/dir avail=opam-version >= "2.1"
    |}]
;;

let%expect_test "parse_value round-trips through Opam_printer" =
  let cases =
    [ {|true|}
    ; {|false|}
    ; {|-1_024|}
    ; {|"hello \"world\""|}
    ; {|a & b | c & !d { e = f }|}
    ; {|[ "foo" {>= "1.0" & with-test} ("a" | "b") ]|}
    ; {|FOO =+= "bar"|}
    ; {|! ? a { b } { c }|}
    ]
  in
  List.iter cases ~f:(fun s ->
    let v = Parser.parse_value ~filename:"<val>" s in
    let printed = Opam_printer.value v in
    let v2 = Parser.parse_value ~filename:"<val>" printed in
    assert (String.equal printed (Opam_printer.value v2));
    Printf.printf "%s\n" printed);
  [%expect
    {|
    true
    false
    -1024
    "hello \"world\""
    a & b | c & !d {e = f}
    ["foo" {>= "1.0" & with-test} ("a" | "b")]
    FOO =+= "bar"
    !?a {b} {c}
    |}]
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
  (* Reject opam-version > 2.0 in Opam_manifest.t parser *)
  (match
     Parser.parse_opam_file ~contents:{|opam-version: "2.1"|} ~filename:"/v21.opam"
   with
   | _ -> Printf.printf "v2.1 opam: UNEXPECTED OK\n"
   | exception Opam_manifest.Bad_version (_, msg) -> Printf.printf "v2.1 opam: %s\n" msg);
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
   | exception Opam_manifest.Bad_format (_, msg) ->
     Printf.printf "url.subpath 2.0: %s\n" msg);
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
