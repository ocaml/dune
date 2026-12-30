open Stdune
open Dune_pkg
module Parser = Dune_pkg.Opam_file_parser

let check_opam_file name contents =
  let filename = Printf.sprintf "/%s.opam" name in
  let ast = Parser.parse ~filename contents in
  let printed = OpamPrinter.opamfile ast in
  ignore (Parser.parse ~filename printed);
  let opam = Parser.parse_opam_file ~contents ~filename in
  assert (List.is_empty (OpamFile.OPAM.format_errors opam));
  let opam2 = Parser.parse_opam_file ~contents:printed ~filename in
  assert (List.is_empty (OpamFile.OPAM.format_errors opam2));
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
    (Option.value (OpamFile.OPAM.synopsis opam) ~default:"")
    (OpamFormula.string_of_formula
       (fun (n, _) -> Dune_lang.Package_name.to_string n)
       (OpamFile.OPAM.depends opam))
    (OpamFilter.to_string (OpamFile.OPAM.available opam))
    (OpamFile.OPAM.url opam
     |> Option.map ~f:(fun u -> OpamUrl.to_string (OpamFile.URL.url u))
     |> Option.value ~default:"")
    (OpamFile.OPAM.url opam
     |> Option.map ~f:(fun u -> List.length (OpamFile.URL.checksum u))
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
  src: "http://example.com/a.tar.gz"
  checksum: "d41d8cd98f00b204e9800998ecf8427e"
}
|}
  in
  Printf.printf
    "kitchen-sink: pkg=%s flags=%d extra_sources=%s depexts=%d env=%d\n"
    (OpamPackage.to_string (OpamFile.OPAM.package opam))
    (List.length (OpamFile.OPAM.flags opam))
    (OpamFile.OPAM.extra_sources opam
     |> List.map ~f:(fun (p, _) -> Path.Local.to_string p)
     |> String.concat ~sep:",")
    (List.length (OpamFile.OPAM.depexts opam))
    (List.length (OpamFile.OPAM.env opam));
  (* 3. Escapes, CRLF line endings, defined pfxop, x-subpath/x-locked *)
  let opam =
    check_opam_file
      "escapes-and-extensions"
      ("opam-version: \"2.0\"\r\n"
       ^ "synopsis: \"line1\\\r\n  line2 \\n\\t\\r\\b\\\"\\\\\\'\\ \\065\\x42\"\r\n"
       ^ "depends: [\"a\" {>= \"1.0\" & ?foo:installed & !(>= \"2.0\")}]\r\n"
       ^ "x-subpath: \"sub/dir\"\r\n"
       ^ "x-locked: \"locked\"\r\n"
       ^ "url {\r\n  src: \"https://example.com/pkg.tar.gz\"\r\n}\r\n")
  in
  Printf.printf
    "escapes: synopsis=%S subpath=%s avail=%s\n"
    (Option.value (OpamFile.OPAM.synopsis opam) ~default:"")
    (OpamFile.OPAM.url opam
     |> Option.bind ~f:OpamFile.URL.subpath
     |> Option.value ~default:"")
    (OpamFilter.to_string (OpamFile.OPAM.available opam));
  [%expect
    {|
    standard: synopsis="Fast, portable, and opinionated build system" deps=ocaml & dune & alcotest & odoc & (foo | bar) avail=arch != "arm32" & (os = "linux" | os = "macos") url=https://github.com/ocaml/dune/releases/download/3.16.0/dune-3.16.0.tbz checksums=2
    kitchen-sink: pkg=kitchen-sink.1.2.3~beta+1 flags=3 extra_sources=a.tar.gz,z.tar.gz depexts=2 env=6
    escapes: synopsis="line1line2 \n\t\r\b\"\\' AB" subpath=sub/dir avail=opam-version >= "2.1"
    |}]
;;

let%expect_test "parse_value round-trips through OpamPrinter" =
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
    let printed = OpamPrinter.value v in
    let v2 = Parser.parse_value ~filename:"<val>" printed in
    assert (String.equal printed (OpamPrinter.value v2));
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
  (* Reject opam-version > 2.0 in OpamFile.OPAM.t parser *)
  (match
     Parser.parse_opam_file ~contents:{|opam-version: "2.1"|} ~filename:"/v21.opam"
   with
   | _ -> Printf.printf "v2.1 opam: UNEXPECTED OK\n"
   | exception OpamFile.Bad_version (_, msg) -> Printf.printf "v2.1 opam: %s\n" msg);
  (* Accept url.subpath on opam-version 2.0 *)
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
   | opam ->
     Printf.printf
       "url.subpath 2.0: OK subpath=%s\n"
       (OpamFile.OPAM.url opam
        |> Option.bind ~f:OpamFile.URL.subpath
        |> Option.value ~default:"None")
   | exception OpamFile.Bad_format (_, msg) -> Printf.printf "url.subpath 2.0: %s\n" msg);
  [%expect
    {|
    dup-2.1: opam-version cannot be repeated
    late-2.1: opam-version must be the first non-comment line
    unterminated-string: unterminated string
    unterminated-comment: unterminated comment
    bad-escape: illegal escape sequence
    bad-envop: Parse error
    sentinel items: 2
    v2.1 opam: unsupported or missing file format version; should be 2.0 or older
    url.subpath 2.0: OK subpath=foo
    |}]
;;

let%expect_test "lexer int rule does not steal _ and rejects integer overflow" =
  let show_value label s =
    match Parser.parse_value ~filename:"<val>" s with
    | v -> Printf.printf "%s: OK %s\n" label (OpamPrinter.value v)
    | exception Parser.Parse_error (_, msg) ->
      Printf.printf "%s: Parse_error %s\n" label msg
    | exception exn -> Printf.printf "%s: EXN %s\n" label (Printexc.to_string exn)
  in
  show_value "underscore" "_";
  show_value "underscore-zero" "_0";
  show_value "underscore-one" "_1";
  show_value "double-underscore" "__";
  show_value "minus-underscore" "-_";
  show_value "int-overflow" "99999999999999999999";
  (match Parser.parse ~filename:"a.opam" "x: _" with
   | f -> Printf.printf "parse x: _: OK %s\n" (OpamPrinter.opamfile f)
   | exception Parser.Parse_error (_, msg) ->
     Printf.printf "parse x: _: Parse_error %s\n" msg
   | exception exn -> Printf.printf "parse x: _: EXN %s\n" (Printexc.to_string exn));
  [%expect
    {|
    underscore: OK _
    underscore-zero: Parse_error Parse error
    underscore-one: Parse_error Parse error
    double-underscore: Parse_error Parse error
    minus-underscore: Parse_error '-' is not a valid token
    int-overflow: Parse_error integer literal overflow
    parse x: _: OK x: _
    |}]
;;

let%expect_test "Path.Local rejects absolute, root, and backslash paths in opam fields" =
  let test label contents =
    match Parser.parse_opam_file ~contents ~filename:"/paths.opam" with
    | opam ->
      let errs =
        OpamFile.OPAM.format_errors opam |> List.map ~f:(fun (k, (_, m)) -> k ^ ": " ^ m)
      in
      let substs = OpamFile.OPAM.substs opam |> List.map ~f:Path.Local.to_string in
      let patches =
        OpamFile.OPAM.patches opam |> List.map ~f:(fun (p, _) -> Path.Local.to_string p)
      in
      let extra_sources =
        OpamFile.OPAM.extra_sources opam
        |> List.map ~f:(fun (p, _) -> Path.Local.to_string p)
      in
      Printf.printf
        "%s: OK substs=[%s] patches=[%s] extra=[%s] errs=[%s]\n"
        label
        (String.concat ~sep:"," substs)
        (String.concat ~sep:"," patches)
        (String.concat ~sep:"," extra_sources)
        (String.concat ~sep:"; " errs)
    | exception Code_error.E e ->
      Printf.printf "%s: Code_error %s\n" label (Dyn.to_string (Code_error.to_dyn e))
    | exception exn -> Printf.printf "%s: EXN %s\n" label (Printexc.to_string exn)
  in
  test
    "abs-patch"
    {|opam-version: "2.0"
patches: ["/etc/passwd"]|};
  test
    "abs-subst"
    {|opam-version: "2.0"
substs: ["/foo"]|};
  test
    "abs-extra-source"
    {|opam-version: "2.0"
extra-source "/foo" { src: "https://example.com/a" }|};
  test
    "root-subst"
    {|opam-version: "2.0"
substs: [""]|};
  test
    "root-patch"
    {|opam-version: "2.0"
patches: ["."]|};
  test
    "root-extra-source"
    {|opam-version: "2.0"
extra-source "" { src: "https://example.com/a" }|};
  test
    "backslash-patch"
    {|opam-version: "2.0"
patches: ["dir\\foo.patch"]|};
  test
    "backslash-escape"
    {|opam-version: "2.0"
patches: ["..\\escape.patch"]|};
  test
    "win-drive-slash"
    {|opam-version: "2.0"
patches: ["C:/foo.patch"]|};
  test
    "win-drive-backslash"
    {|opam-version: "2.0"
patches: ["C:\\foo.patch"]|};
  test
    "win-drive-rel"
    {|opam-version: "2.0"
patches: ["C:foo.patch"]|};
  test
    "digit-colon"
    {|opam-version: "2.0"
patches: ["1:foo.patch"]|};
  test
    "leading-backslash"
    {|opam-version: "2.0"
patches: ["\\foo.patch"]|};
  test
    "root-dot-slash"
    {|opam-version: "2.0"
patches: ["./"]|};
  test
    "root-a-dotdot"
    {|opam-version: "2.0"
patches: ["a/.."]|};
  [%expect
    {|
    abs-patch: OK substs=[] patches=[] extra=[] errs=[patches: path must be relative]
    abs-subst: OK substs=[] patches=[] extra=[] errs=[substs: path must be relative]
    abs-extra-source: OK substs=[] patches=[] extra=[] errs=[extra-source: path must be relative]
    root-subst: OK substs=[] patches=[] extra=[] errs=[substs: path must not be empty or root]
    root-patch: OK substs=[] patches=[] extra=[] errs=[patches: path must not be empty or root]
    root-extra-source: OK substs=[] patches=[] extra=[] errs=[extra-source: path must not be empty or root]
    backslash-patch: OK substs=[] patches=[dir/foo.patch] extra=[] errs=[]
    backslash-escape: OK substs=[] patches=[] extra=[] errs=[patches: path escapes source directory]
    win-drive-slash: OK substs=[] patches=[] extra=[] errs=[patches: path must be relative]
    win-drive-backslash: OK substs=[] patches=[] extra=[] errs=[patches: path must be relative]
    win-drive-rel: OK substs=[] patches=[] extra=[] errs=[patches: path must be relative]
    digit-colon: OK substs=[] patches=[] extra=[] errs=[patches: path must be relative]
    leading-backslash: OK substs=[] patches=[] extra=[] errs=[patches: path must be relative]
    root-dot-slash: OK substs=[] patches=[] extra=[] errs=[patches: path must not be empty or root]
    root-a-dotdot: OK substs=[] patches=[] extra=[] errs=[patches: path must not be empty or root]
    |}]
;;

let%expect_test
    "bug: OpamFilter interpolation, resolve_ident_raw, and Package_variable_name.decode"
  =
  let catch label f =
    match f () with
    | s -> Printf.printf "%s: OK %s\n" label s
    | exception Code_error.E e ->
      Printf.printf "%s: Code_error %s\n" label (Dyn.to_string (Code_error.to_dyn e))
    | exception User_error.E msg ->
      Printf.printf "%s: User_error %s\n" label (User_message.to_string msg)
    | exception exn -> Printf.printf "%s: EXN %s\n" label (Printexc.to_string exn)
  in
  let empty_env _ = None in
  catch "eval_to_bool-empty-var" (fun () ->
    string_of_bool
      (OpamFilter.eval_to_bool
         ~default:false
         empty_env
         (FOp (FString "%{}%", Eq, FString "x"))));
  catch "partial_eval-empty-var" (fun () ->
    OpamFilter.to_string (OpamFilter.partial_eval empty_env (FString "%{foo:}%")));
  catch "expand_string-empty-var" (fun () ->
    OpamFilter.expand_string empty_env "%{?yes:no}%");
  let show_fident label s =
    catch label (fun () ->
      let pkgs, var, conv = OpamFilter.filter_ident_of_string s in
      let pkgs =
        List.map pkgs ~f:(function
          | None -> "_"
          | Some p -> Dune_lang.Package_name.to_string p)
        |> String.concat ~sep:"+"
      in
      let conv =
        match conv with
        | None -> "None"
        | Some (t, f) -> Printf.sprintf "Some(%S,%S)" t f
      in
      Printf.sprintf
        "pkgs=[%s] var=%S conv=%s"
        pkgs
        (Dune_lang.Package_variable_name.to_string var)
        conv)
  in
  show_fident "opam22-converter" "?conf-g++:installed?yes:no:";
  show_fident "opam22-extra-colon" "?foo:bar:baz:";
  let env_b_true
        ({ OpamFilter.Full_variable.scope; variable } : OpamFilter.Full_variable.t)
    =
    match scope, Dune_lang.Package_variable_name.to_string variable with
    | Package p, "flag" when String.equal (Dune_lang.Package_name.to_string p) "b" ->
      Some (OpamFilter.S "true")
    | _ -> None
  in
  catch "resolve-a+b" (fun () ->
    OpamFilter.expand_string env_b_true "%{a+b:flag?yes:no}%");
  catch "resolve-b+a" (fun () ->
    OpamFilter.expand_string env_b_true "%{b+a:flag?yes:no}%");
  catch "var-decode-empty" (fun () ->
    let ast = Dune_sexp.Parser.parse_string ~fname:"<test>" ~mode:Single {|""|} in
    let v =
      Dune_sexp.Decoder.parse Dune_lang.Package_variable_name.decode Univ_map.empty ast
    in
    Dune_lang.Package_variable_name.to_string v);
  [%expect
    {|
    eval_to_bool-empty-var: EXN Failure("Variable name can't be empty")
    partial_eval-empty-var: EXN Failure("Variable name can't be empty")
    expand_string-empty-var: EXN Failure("Variable name can't be empty")
    opam22-converter: OK pkgs=[conf-g++] var="installed?yes:no" conv=None
    opam22-extra-colon: OK pkgs=[foo] var="bar:baz" conv=None
    resolve-a+b: OK yes
    resolve-b+a: OK no
    var-decode-empty: User_error "" is an invalid variable name.
    |}]
;;

let%expect_test "Dune_lang.Url.split_url and bug: Source.kind relative file://" =
  let wayback = "https://web.archive.org/web/20230101/https://example.com/a.tar.gz" in
  (match OpamUrl.of_string wayback with
   | u -> Printf.printf "Url.of_string wayback: OK %s\n" (OpamUrl.to_string u)
   | exception OpamUrl.Parse_error msg ->
     Printf.printf "Url.of_string wayback: Parse_error %s\n" msg);
  let opam =
    Parser.parse_opam_file
      ~contents:(Printf.sprintf "opam-version: \"2.0\"\nurl { src: %S }\n" wayback)
      ~filename:"/wayback.opam"
  in
  Printf.printf
    "parse_opam_file wayback: OK %s\n"
    (OpamFile.OPAM.url opam
     |> Option.map ~f:(fun u -> OpamUrl.to_string (OpamFile.URL.url u))
     |> Option.value ~default:"NONE");
  List.iter
    [ "git nested", "git://host/prefix/https://other"
    ; "https query", "https://example.com?url=https://other.com/a.tar.gz"
    ; "https frag", "https://example.com#https://other.com"
    ; "git query", "git://example.com?url=https://other.com"
    ; "git frag", "git://example.com#https://other.com"
    ; "https authority", "https://foo://bar"
    ; "file backslash", "file://dir\\https://bar"
    ]
    ~f:(fun (label, s) ->
      match OpamUrl.of_string s with
      | u ->
        Printf.printf
          "%s: transport=%S path=%S hash=%s\n"
          label
          u.transport
          u.path
          (Option.value u.hash ~default:"None")
      | exception OpamUrl.Parse_error msg ->
        Printf.printf "%s: Parse_error %s\n" label msg);
  let rel_file_src =
    { Source.url = Loc.none, OpamUrl.of_string "file://relative/path"
    ; checksum = None
    ; subpath = None
    }
  in
  (match Source.kind rel_file_src with
   | `Fetch -> Printf.printf "Source.kind relative file://: Fetch\n"
   | `Directory_or_archive p ->
     Printf.printf "Source.kind relative file://: Dir %s\n" (Path.External.to_string p)
   | exception Code_error.E e ->
     Printf.printf
       "Source.kind relative file://: Code_error %s\n"
       (Dyn.to_string (Code_error.to_dyn e)));
  [%expect
    {|
    Url.of_string wayback: OK https://web.archive.org/web/20230101/https://example.com/a.tar.gz
    parse_opam_file wayback: OK https://web.archive.org/web/20230101/https://example.com/a.tar.gz
    git nested: transport="git" path="host/prefix/https://other" hash=None
    https query: transport="https" path="example.com?url=https://other.com/a.tar.gz" hash=None
    https frag: transport="https" path="example.com" hash=https://other.com
    git query: transport="git" path="example.com?url=https://other.com" hash=None
    git frag: transport="git" path="example.com" hash=https://other.com
    https authority: transport="https" path="foo://bar" hash=None
    file backslash: transport="file" path="dir\\https://bar" hash=None
    Source.kind relative file://: Code_error ("Path.External.of_string: relative path given", { t = "relative/path" })
    |}]
;;

let%expect_test "Opam_repo.all_packages_versions_map ignores non-opam package names" =
  let dir = Path.of_string "opam_repo_invalid_pkg_name" in
  Path.rm_rf dir;
  let pkg_dir = Path.relative dir "packages/foo/foo.1.0" in
  Path.mkdir_p pkg_dir;
  Io.write_file_exn (Path.relative pkg_dir "opam") "opam-version: \"2.0\"\n";
  let repo = Opam_repo.of_opam_repo_dir_path Loc.none dir in
  let test name =
    let pkg = Dune_lang.Package_name.of_string name in
    match Opam_repo.all_packages_versions_map [ repo ] pkg with
    | m -> Printf.printf "%S: OK count=%d\n" name (OpamPackage.Version.Map.cardinal m)
    | exception Code_error.E e ->
      Printf.printf "%S: Code_error %s\n" name (Dyn.to_string (Code_error.to_dyn e))
    | exception exn -> Printf.printf "%S: EXN %s\n" name (Printexc.to_string exn)
  in
  test "foo";
  test ".";
  test "..";
  test "../../x";
  test "/abs";
  Path.rm_rf dir;
  [%expect
    {|
    "foo": OK count=1
    ".": OK count=0
    "..": OK count=0
    "../../x": OK count=0
    "/abs": OK count=0
    |}]
;;

let%expect_test
    "bug: OPAM parser empty lists, depexts, commands, 2.0.x, flags, and x-fields"
  =
  let parse contents =
    match Parser.parse_opam_file ~contents ~filename:"/fields.opam" with
    | opam -> Ok opam
    | exception OpamFile.Bad_format (_, msg) -> Error ("Bad_format: " ^ msg)
    | exception OpamFile.Bad_version (_, msg) -> Error ("Bad_version: " ^ msg)
  in
  let show_errs opam =
    OpamFile.OPAM.format_errors opam
    |> List.map ~f:(fun (k, (_, m)) -> k ^ ": " ^ m)
    |> String.concat ~sep:"; "
  in
  (* 1. ast_unwrap_list_depth on empty [] *)
  (match
     parse
       {|opam-version: "2.0"
depexts: []
setenv: []
build-env: []
pin-depends: []|}
   with
   | Ok opam ->
     Printf.printf
       "empty-lists: depexts=%d errs=[%s]\n"
       (List.length (OpamFile.OPAM.depexts opam))
       (show_errs opam)
   | Error e -> Printf.printf "empty-lists: %s\n" e);
  (* 2. ast_depexts bracketing forms *)
  let show_depexts opam =
    OpamFile.OPAM.depexts opam
    |> List.map ~f:(fun (pkgs, filter) ->
      let pkgs =
        OpamFile.Sys_pkg.Set.to_list pkgs
        |> List.map ~f:OpamFile.Sys_pkg.to_string
        |> String.concat ~sep:","
      in
      Printf.sprintf "[%s]{%s}" pkgs (OpamFilter.to_string filter))
    |> String.concat ~sep:"; "
  in
  List.iter
    [ ( "depexts-outer-unbracketed"
      , {|opam-version: "2.0"
depexts: ["git"] {os = "linux"}|}
      )
    ; ( "depexts-single"
      , {|opam-version: "2.0"
depexts: [ "git" {os = "linux"} ]|}
      )
    ; ( "depexts-mixed"
      , {|opam-version: "2.0"
depexts: [ ["foo"] {os = "linux"} "bar" {os = "macos"} ]|}
      )
    ]
    ~f:(fun (label, contents) ->
      match parse contents with
      | Ok opam ->
        Printf.printf "%s: [%s] errs=[%s]\n" label (show_depexts opam) (show_errs opam)
      | Error e -> Printf.printf "%s: %s\n" label e);
  (* 3. parse_commands on empty [] *)
  (match
     parse
       {|opam-version: "2.0"
build: []
install: []|}
   with
   | Ok opam ->
     Printf.printf
       "empty-commands: build=%d install=%d\n"
       (List.length (OpamFile.OPAM.build opam))
       (List.length (OpamFile.OPAM.install opam))
   | Error e -> Printf.printf "empty-commands: %s\n" e);
  (match
     parse
       {|opam-version: "2.0"
build: [] { dev }|}
   with
   | Ok opam ->
     Printf.printf
       "filtered-empty-command: build=%d errs=[%s]\n"
       (List.length (OpamFile.OPAM.build opam))
       (show_errs opam)
   | Error e -> Printf.printf "filtered-empty-command: %s\n" e);
  (* 4. opam-version 2.0.1 vs url.subpath and x-subpath *)
  (match
     parse
       {|opam-version: "2.0.1"
x-subpath: "pkg"
url { src: "https://example.com/a.tar.gz" }|}
   with
   | Ok opam ->
     Printf.printf
       "v2.0.1-x-subpath: subpath=%s avail=%s\n"
       (OpamFile.OPAM.url opam
        |> Option.bind ~f:OpamFile.URL.subpath
        |> Option.value ~default:"None")
       (OpamFilter.to_string (OpamFile.OPAM.available opam))
   | Error e -> Printf.printf "v2.0.1-x-subpath: %s\n" e);
  (match
     parse
       {|opam-version: "2.0.1"
url {
  src: "https://example.com/a.tar.gz"
  subpath: "pkg"
}|}
   with
   | Ok opam ->
     Printf.printf
       "v2.0.1-url-subpath: OK subpath=%s\n"
       (OpamFile.OPAM.url opam
        |> Option.bind ~f:OpamFile.URL.subpath
        |> Option.value ~default:"None")
   | Error e -> Printf.printf "v2.0.1-url-subpath: %s\n" e);
  (* 5. duplicate x-subpath and x-locked error message *)
  (match
     parse
       {|opam-version: "2.0"
x-subpath: 123
x-subpath: "ok"
url { src: "https://example.com/a.tar.gz" }|}
   with
   | Ok opam ->
     Printf.printf
       "dup-x-subpath: OK subpath=%s errs=[%s]\n"
       (OpamFile.OPAM.url opam
        |> Option.bind ~f:OpamFile.URL.subpath
        |> Option.value ~default:"None")
       (show_errs opam)
   | Error e -> Printf.printf "dup-x-subpath: %s\n" e);
  (match
     parse
       {|opam-version: "2.0"
x-subpath: "first"
x-subpath: "second"
url { src: "https://example.com/a.tar.gz" }|}
   with
   | Ok opam ->
     Printf.printf
       "dup-x-subpath-valid: subpath=%s errs=[%s]\n"
       (OpamFile.OPAM.url opam
        |> Option.bind ~f:OpamFile.URL.subpath
        |> Option.value ~default:"None")
       (show_errs opam)
   | Error e -> Printf.printf "dup-x-subpath-valid: %s\n" e);
  (match
     parse
       {|opam-version: "2.0"
x-locked: "first"
x-locked: "second"|}
   with
   | Ok opam ->
     Printf.printf
       "dup-x-locked-valid: avail=%s errs=[%s]\n"
       (OpamFilter.to_string (OpamFile.OPAM.available opam))
       (show_errs opam)
   | Error e -> Printf.printf "dup-x-locked-valid: %s\n" e);
  (match
     parse
       {|opam-version: "2.0"
x-locked: true|}
   with
   | Ok _ -> Printf.printf "x-locked-bool: UNEXPECTED OK\n"
   | Error e -> Printf.printf "x-locked-bool: %s\n" e);
  [%expect
    {|
    empty-lists: depexts=0 errs=[]
    depexts-outer-unbracketed: [[git]{os = "linux"}] errs=[]
    depexts-single: [] errs=[depexts: expected string]
    depexts-mixed: [] errs=[depexts: expected list]
    empty-commands: build=0 install=0
    filtered-empty-command: build=1 errs=[]
    v2.0.1-x-subpath: subpath=pkg avail=opam-version >= "2.1"
    v2.0.1-url-subpath: OK subpath=pkg
    dup-x-subpath: Bad_format: Field x-subpath must be a string
    dup-x-subpath-valid: subpath=first errs=[x-subpath: Duplicate field x-subpath]
    dup-x-locked-valid: avail=opam-version >= "2.1" errs=[x-locked: Duplicate field x-locked]
    x-locked-bool: Bad_format: Field x-locked must be a string
    |}]
;;

let%expect_test
    "bug: parse_dot_config, OpamPrinter, Layer 1 opam-version, and error Loc.t spans"
  =
  let show_dot_config label contents =
    match Parser.parse_dot_config ~contents ~filename:"/pkg.config" with
    | vars ->
      let s =
        List.map vars ~f:(fun (k, v) ->
          let v =
            match v with
            | OpamFilter.B b -> string_of_bool b
            | S s -> Printf.sprintf "%S" s
            | L l -> "[" ^ String.concat ~sep:"," l ^ "]"
          in
          Dune_lang.Package_variable_name.to_string k ^ "=" ^ v)
        |> String.concat ~sep:", "
      in
      Printf.printf "%s: OK [%s]\n" label s
    | exception OpamFile.Bad_format (_, msg) ->
      Printf.printf "%s: Bad_format %s\n" label msg
    | exception OpamFile.Bad_version (_, msg) ->
      Printf.printf "%s: Bad_version %s\n" label msg
  in
  show_dot_config "dot-config-versionless-2.0" {|variables { foo: "bar" }|};
  (* OpamPrinter.nopatch_version / nopatch on dotted prerelease *)
  let maj, min = OpamPrinter.nopatch "2.1~rc.1" in
  Printf.printf
    "nopatch 2.1~rc.1: str=%S pair=(%d,%d)\n"
    (OpamPrinter.nopatch_version "2.1~rc.1")
    maj
    min;
  let huge_maj, huge_min = OpamPrinter.nopatch "9223372036854775810.0" in
  Printf.printf "nopatch huge: saturated=%b min=%d\n" (huge_maj = max_int) huge_min;
  (match
     Parser.parse
       ~filename:"rc.opam"
       {|name: "x"
opam-version: "2.1~rc.1"|}
   with
   | _ -> Printf.printf "late-2.1~rc.1: OK (should reject)\n"
   | exception Parser.Parse_error (_, msg) ->
     Printf.printf "late-2.1~rc.1: Parse_error %s\n" msg);
  (* OpamPrinter.format_items blank line on elided empty list *)
  let elided =
    OpamPrinter.opamfile
      { file_name = "elide.opam"
      ; file_contents =
          [ { pos = Loc.none
            ; pelem = Variable ("a", { pos = Loc.none; pelem = String "1" })
            }
          ; { pos = Loc.none
            ; pelem = Variable ("b", { pos = Loc.none; pelem = List [] })
            }
          ; { pos = Loc.none
            ; pelem = Variable ("c", { pos = Loc.none; pelem = String "2" })
            }
          ]
      }
  in
  Printf.printf "elided-list: %S\n" elided;
  (* OpamPrinter.escape_string drops \r on round-trip *)
  let crlf_printed = OpamPrinter.value { pos = Loc.none; pelem = String "a\r\nb" } in
  let crlf_reparsed =
    match (Parser.parse_value ~filename:"<v>" crlf_printed).pelem with
    | String s -> s
    | _ -> "<non-string>"
  in
  Printf.printf "crlf-roundtrip: printed=%S reparsed=%S\n" crlf_printed crlf_reparsed;
  (* Layer 1 opam-version vs OpamPrinter *)
  (match
     Parser.parse
       ~filename:"v21.opam"
       {|opam-version: "2.1"
opam-version: 1|}
   with
   | ast ->
     (match OpamPrinter.opamfile ast with
      | _ -> Printf.printf "dup-nonstring-2.1: OK\n"
      | exception exn ->
        Printf.printf
          "dup-nonstring-2.1: parse OK, printer EXN %s\n"
          (Printexc.to_string exn))
   | exception Parser.Parse_error (_, msg) ->
     Printf.printf "dup-nonstring-2.1: Parse_error %s\n" msg);
  (match
     Parser.parse
       ~filename:"v21opt.opam"
       {|opam-version: "2.1" { foo }
opam-version: "2.0"|}
   with
   | _ -> Printf.printf "opt-2.1: OK\n"
   | exception Parser.Parse_error (_, msg) ->
     Printf.printf "opt-2.1: Parse_error %s\n" msg);
  (* Opam_file.opam_file_of_string_exn relative path becomes absolute in Loc.t *)
  (match
     Opam_file.opam_file_of_string_exn
       ~contents:
         {|opam-version: "2.0"
name: |}
       (Path.of_string "rel/foo.opam")
   with
   | _ -> Printf.printf "opam_file_loc: UNEXPECTED OK\n"
   | exception User_error.E msg ->
     let fname =
       match msg.loc with
       | None -> "<none>"
       | Some loc -> (Loc.start loc).pos_fname
     in
     Printf.printf
       "opam_file_loc: is_relative=%b suffix=%b\n"
       (Filename.is_relative fname)
       (String.ends_with ~suffix:"rel/foo.opam" fname));
  (* Layer 2 off-by-one-token Loc.t spans *)
  let show_loc = function
    | None -> "<none>"
    | Some loc ->
      let s = Loc.start loc in
      let e = Loc.stop loc in
      Printf.sprintf
        "%d:%d-%d:%d"
        s.pos_lnum
        (s.pos_cnum - s.pos_bol)
        e.pos_lnum
        (e.pos_cnum - e.pos_bol)
  in
  let opam_bad_name =
    Parser.parse_opam_file
      ~contents:
        {|opam-version: "2.0"
name: 123
synopsis: "bar"|}
      ~filename:"/span.opam"
  in
  List.iter (OpamFile.OPAM.format_errors opam_bad_name) ~f:(fun (k, (loc, m)) ->
    Printf.printf "bad-name-span: %s @ %s (%s)\n" k (show_loc loc) m);
  (match
     Parser.parse_opam_file
       ~contents:
         {|name: "foo"
opam-version: "2.1"
synopsis: "bar"|}
       ~filename:"/span2.opam"
   with
   | _ -> Printf.printf "late-v21-span: UNEXPECTED OK\n"
   | exception OpamFile.Bad_format (loc, m) ->
     Printf.printf "late-v21-span: Bad_format @ %s (%s)\n" (show_loc loc) m
   | exception OpamFile.Bad_version (loc, m) ->
     Printf.printf "late-v21-span: Bad_version @ %s (%s)\n" (show_loc loc) m);
  let opam_bad_field =
    Parser.parse_opam_file
      ~contents:
        {|opam-version: "2.0"
unknown-foo: 123
synopsis: "bar"|}
      ~filename:"/span3.opam"
  in
  List.iter (OpamFile.OPAM.format_errors opam_bad_field) ~f:(fun (k, (loc, m)) ->
    Printf.printf "skip-bad-field-span: %s @ %s (%s)\n" k (show_loc loc) m);
  [%expect
    {|
    dot-config-versionless-2.0: OK [foo="bar"]
    nopatch 2.1~rc.1: str="2.1" pair=(2,1)
    nopatch huge: saturated=true min=0
    late-2.1~rc.1: Parse_error opam-version must be the first non-comment line
    elided-list: "a: \"1\"\nc: \"2\""
    crlf-roundtrip: printed="\"\"\"\na\\r\nb\"\"\"" reparsed="\na\r\nb"
    dup-nonstring-2.1: Parse_error opam-version cannot be repeated
    opt-2.1: OK
    opam_file_loc: is_relative=true suffix=true
    bad-name-span: name @ 2:6-2:9 (expected string)
    late-v21-span: Bad_format @ 2:0-2:19 (opam-version must be the first non-comment line)
    skip-bad-field-span: unknown-foo @ 2:0-2:16 (Invalid field unknown-foo)
    |}]
;;

let%expect_test "bug: OpamFormula.map_up_formula and to_atom_formula" =
  let opam =
    Parser.parse_opam_file
      ~contents:
        {|opam-version: "2.0"
depends: [ ("local_a" | "local_b") "ext" ]|}
      ~filename:"/formula.opam"
  in
  let removed =
    Dependency_formula.remove_packages
      (Dependency_formula.of_filtered_formula (OpamFile.OPAM.depends opam))
      (Dune_lang.Package_name.Set.of_list
         [ Dune_lang.Package_name.of_string "local_a"
         ; Dune_lang.Package_name.of_string "local_b"
         ])
  in
  Printf.printf
    "remove_packages: %s\n"
    (Dyn.to_string (Dependency_formula.to_dyn removed));
  let calls = ref 0 in
  ignore
    (OpamFormula.map_up_formula
       (fun x ->
          incr calls;
          x)
       (Atom "a"));
  Printf.printf "map_up_formula calls on Atom: %d\n" !calls;
  let opam_undef =
    Parser.parse_opam_file
      ~contents:
        {|opam-version: "2.0"
depends: [ "foo" { >= undef1 & < undef2 } ]|}
      ~filename:"/undef.opam"
  in
  let filtered =
    OpamFilter.filter_deps
      ~build:true
      ~post:false
      ~dev:false
      ~default:false
      (OpamFile.OPAM.depends opam_undef)
  in
  let atom_names =
    OpamFormula.atoms filtered
    |> List.map ~f:(fun (n, _) -> Dune_lang.Package_name.to_string n)
    |> String.concat ~sep:","
  in
  Printf.printf "undef-version-atoms: [%s]\n" atom_names;
  [%expect
    {|
    remove_packages: And [ Block Empty; Atom ("ext", Empty) ]
    map_up_formula calls on Atom: 2
    undef-version-atoms: []
    |}]
;;

let show_sources contents =
  let opam = Parser.parse_opam_file ~filename:"/sources.opam" ~contents in
  let show_url name url =
    Printf.printf "%s: %s\n" name (OpamUrl.to_string (OpamFile.URL.url url));
    List.iter (OpamFile.URL.checksum url) ~f:(fun hash ->
      Printf.printf "  %s\n" (Checksum.to_string hash));
    List.iter (OpamFile.URL.mirrors url) ~f:(fun mirror ->
      Printf.printf "  mirror: %s\n" (OpamUrl.to_string mirror))
  in
  Option.iter (OpamFile.OPAM.url opam) ~f:(show_url "url");
  List.iter (OpamFile.OPAM.extra_sources opam) ~f:(fun (path, url) ->
    show_url (Path.Local.to_string path) url);
  Option.iter (OpamFile.OPAM.synopsis opam) ~f:(Printf.printf "synopsis: %s\n");
  List.iter (OpamFile.OPAM.format_errors opam) ~f:(fun (field, (_, msg)) ->
    Printf.printf "%s: %s\n" field msg)
;;

let%expect_test "extra-source sections compare normalized paths" =
  show_sources
    {|opam-version: "2.0"
extra-source "patches/tmp/../fix" { src: "https://example.org/first" }
extra-source "./patches/fix" { src: "https://example.org/second" }|};
  [%expect
    {|
    patches/fix: https://example.org/first
    extra-source: Duplicate section extra-source
    |}]
;;

let%expect_test "malformed extra-source sections leave later sources intact" =
  show_sources
    {|opam-version: "2.0"
extra-source { src: "https://example.org/unnamed" }
extra-source "../outside" { src: "https://example.org/outside" }
extra-source "fix" { mirrors: ["https://example.org/mirror"] }
extra-source "fix" { src: "https://example.org/fix" }|};
  [%expect
    {|
    fix: https://example.org/fix
    extra-source: missing URL
    extra-source: path escapes source directory
    extra-source: missing extra-source name
    |}]
;;

let%expect_test "src takes precedence over archive in either order" =
  List.iter
    [ {|archive: "https://example.org/archive" src: "https://example.org/src"|}
    ; {|src: "https://example.org/src" archive: "https://example.org/archive"|}
    ]
    ~f:(fun fields ->
      show_sources (Printf.sprintf "opam-version: \"2.0\"\nurl { %s }" fields));
  [%expect
    {|
    url: https://example.org/src
    url.archive: Too many URLs
    url: https://example.org/src
    url.archive: Too many URLs
    |}]
;;

let%expect_test "a malformed checksum list preserves the URL, mirrors and later fields" =
  show_sources
    {|opam-version: "2.0"
url {
  src: "https://example.org/a.tgz"
  checksum: ["md5=d41d8cd98f00b204e9800998ecf8427e" "sha256=abc"]
  mirrors: ["https://mirror.example.org/a.tgz"]
}
synopsis: "Still parsed"|};
  [%expect
    {|
    url: https://example.org/a.tgz
      mirror: https://mirror.example.org/a.tgz
    synopsis: Still parsed
    url.checksum: invalid checksum
    |}]
;;
