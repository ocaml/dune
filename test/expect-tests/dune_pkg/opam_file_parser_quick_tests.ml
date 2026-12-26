open Base
open Base_quickcheck.Export
module Parser = Dune_pkg.Opam_file_parser

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 500
  ; sizes = Sequence.cycle_list_exn (List.init 10 ~f:Fn.id)
  }
;;

let old_parse_file ~filename s =
  try Ok (OpamParser.FullPos.string s filename) with
  | OpamLexer.Error msg -> Error msg
  | Stdlib.Parsing.Parse_error -> Error "Parse error"
  | Failure msg -> Error msg
;;

let new_parse_file ~filename s =
  try Ok (Parser.parse ~filename s) with
  | Parser.Parse_error (_, msg) -> Error msg
  | Failure msg -> Error msg
;;

let old_parse_value s =
  try Ok (OpamParser.FullPos.value_from_string s "<test>") with
  | OpamLexer.Error msg -> Error msg
  | Stdlib.Parsing.Parse_error -> Error "Parse error"
  | Failure msg -> Error msg
;;

let new_parse_value s =
  try Ok (Parser.parse_value ~filename:"<test>" s) with
  | Parser.Parse_error (_, msg) -> Error msg
  | Failure msg -> Error msg
;;

let old_parse_opam ~filename s =
  let fn = OpamFilename.raw filename in
  let pos = OpamTypesBase.pos_file fn in
  try
    let syntax = OpamFile.Syntax.of_string (OpamFile.make fn) s in
    Ok (OpamPp.parse OpamFile.OPAM.pp_raw_fields ~pos syntax.file_contents)
  with
  | OpamPp.Bad_version (_, msg) -> Error (`Version msg)
  | OpamPp.Bad_format (_, msg) -> Error (`Format msg)
  | Failure msg -> Error (`Other msg)
;;

let new_parse_opam ~filename s =
  try Ok (Parser.parse_opam_file ~contents:s ~filename) with
  | OpamPp.Bad_version (_, msg) -> Error (`Version msg)
  | OpamPp.Bad_format (_, msg) -> Error (`Format msg)
  | Failure msg -> Error (`Other msg)
;;

module Gen_syntax = struct
  open Base_quickcheck.Generator

  let ws =
    of_list
      [ " "
      ; "\t"
      ; "\n"
      ; "\r\n"
      ; "  \n  "
      ; " # comment\n"
      ; " (* c *) "
      ; " (* a (* b *) c *) "
      ]
  ;;

  let ident =
    of_list
      [ "a"
      ; "foo"
      ; "foo-bar"
      ; "foo_bar"
      ; "with-test"
      ; "pkg:var"
      ; "a+b:c"
      ; "_:var"
      ; "opam-version"
      ; "x-custom"
      ; "A1_b-2"
      ]
  ;;

  let relop = of_list [ "="; "!="; ">="; ">"; "<="; "<"; "~" ]
  let envop = of_list [ "+="; "=+"; "=+="; ":="; "=:" ]
  let pfxop = of_list [ "!"; "?" ]

  let str_lit =
    of_list
      [ {|""|}
      ; {|"hello"|}
      ; {|"a\nb\tc\"\\\' \065\x42"|}
      ; "\"line1\\\n  line2\""
      ; "\"line1\nline2\""
      ; "\"line1\r\nline2\""
      ; {|""""""|}
      ; {|"""triple"""|}
      ; "\"\"\"multi\nline\r\n\"quote\" \"\"two\"\"\"\"\""
      ; {|"""esc\n\t\\"""|}
      ]
  ;;

  let int_lit = of_list [ "0"; "42"; "-17"; "1_000"; "-0_5" ]
  let bool_lit = of_list [ "true"; "false" ]
  let atom = union [ ident; str_lit; int_lit; bool_lit ]

  let value =
    fixed_point (fun self ->
      size
      >>= fun n ->
      if n <= 0
      then atom
      else (
        let sub = with_size self ~size:(n / 2) in
        let list_of_sub =
          int_inclusive 0 3
          >>= fun k ->
          both (list_with_length sub ~length:k) ws
          >>| fun (xs, s) -> String.concat ~sep:s xs
        in
        union
          [ atom
          ; (both (both atom relop) (both atom (both ws ws))
             >>| fun ((a, op), (b, (w1, w2))) -> a ^ w1 ^ op ^ w2 ^ b)
          ; (both (both atom envop) (both atom (both ws ws))
             >>| fun ((a, op), (b, (w1, w2))) -> a ^ w1 ^ op ^ w2 ^ b)
          ; (both (both relop atom) ws >>| fun ((op, a), w) -> op ^ w ^ a)
          ; (both (both pfxop sub) ws >>| fun ((op, v), w) -> op ^ w ^ v)
          ; (both (both sub sub) (both ws ws)
             >>| fun ((a, b), (w1, w2)) -> a ^ w1 ^ "&" ^ w2 ^ b)
          ; (both (both sub sub) (both ws ws)
             >>| fun ((a, b), (w1, w2)) -> a ^ w1 ^ "|" ^ w2 ^ b)
          ; (list_of_sub >>| fun xs -> "[" ^ xs ^ "]")
          ; (list_of_sub >>| fun xs -> "(" ^ xs ^ ")")
          ; (both (both sub list_of_sub) ws >>| fun ((v, xs), w) -> v ^ w ^ "{" ^ xs ^ "}")
          ]))
  ;;

  let item =
    fixed_point (fun self ->
      size
      >>= fun n ->
      let var =
        both (both ident (with_size value ~size:(Int.min n 4))) (both ws ws)
        >>| fun ((k, v), (w1, w2)) -> k ^ w1 ^ ":" ^ w2 ^ v
      in
      if n <= 1
      then var
      else (
        let sub_items =
          int_inclusive 0 2
          >>= fun k ->
          list_with_length (with_size self ~size:(n / 2)) ~length:k
          >>| String.concat ~sep:"\n"
        in
        union
          [ var
          ; (both (both ident sub_items) ws
             >>| fun ((k, body), w) -> k ^ w ^ "{\n" ^ body ^ "\n}")
          ; (both (both ident str_lit) (both sub_items (both ws ws))
             >>| fun ((k, name), (body, (w1, w2))) ->
             k ^ w1 ^ name ^ w2 ^ "{\n" ^ body ^ "\n}")
          ]))
  ;;

  let file =
    let header =
      of_list
        [ ""
        ; "opam-version: \"2.0\"\n"
        ; "opam-version: \"2.1\"\n"
        ; "opam-version: \"2.2\"\n"
        ; "# comment\nopam-version: \"2.0\"\n"
        ]
    in
    both header (int_inclusive 0 4 >>= fun k -> both (list_with_length item ~length:k) ws)
    >>| fun (hdr, (items, trailing)) -> hdr ^ String.concat ~sep:"\n" items ^ trailing
  ;;
end

module Gen_fuzz = struct
  open Base_quickcheck.Generator

  let opam_chunk =
    of_list
      [ "opam-version"
      ; "version"
      ; "depends"
      ; "url"
      ; "true"
      ; "false"
      ; "foo"
      ; "a:b"
      ; "a+b:c"
      ; "_"
      ; "0"
      ; "-1"
      ; "1_2"
      ; "-_"
      ; ":"
      ; "{"
      ; "}"
      ; "["
      ; "]"
      ; "("
      ; ")"
      ; "&"
      ; "|"
      ; "="
      ; "!="
      ; ">="
      ; ">"
      ; "<="
      ; "<"
      ; "~"
      ; "!"
      ; "?"
      ; "+="
      ; "=+"
      ; "=+="
      ; ":="
      ; "=:"
      ; "=:="
      ; "\""
      ; "\"\""
      ; "\"\"\""
      ; "\"a\""
      ; "\"2.0\""
      ; "\"2.1\""
      ; "\"2.2\""
      ; "\\"
      ; "\\n"
      ; "\\x41"
      ; "\\065"
      ; "\\999"
      ; "\\z"
      ; "#"
      ; "(*"
      ; "*)"
      ; " "
      ; "\t"
      ; "\n"
      ; "\r"
      ; "\r\n"
      ; "@"
      ; "$"
      ]
  ;;

  let fuzz_string =
    int_inclusive 0 20
    >>= fun len -> list_with_length opam_chunk ~length:len >>| String.concat ~sep:""
  ;;
end

module Gen_opam = struct
  open Base_quickcheck.Generator

  let pkg_name = of_list [ "ocaml"; "dune"; "base"; "lwt"; "a-b_c+1"; "foo" ]
  let ver_str = of_list [ "1.0"; "2.3.4"; "v0.16.0"; "1.0~alpha+1"; "0.0.1" ]
  let str_val = of_list [ {|"hello"|}; {|"  trimmed  "|}; {|"""multi\nline"""|}; {|""|} ]

  let filter_expr =
    fixed_point (fun self ->
      size
      >>= fun n ->
      let atom =
        of_list
          [ "with-test"
          ; "with-doc"
          ; "build"
          ; "dev"
          ; "post"
          ; "true"
          ; "false"
          ; "os = \"linux\""
          ; "arch != \"arm32\""
          ; "os-family = \"debian\""
          ; "foo:installed"
          ; "42"
          ]
      in
      if n <= 0
      then atom
      else (
        let sub = with_size self ~size:(n / 2) in
        union
          [ atom
          ; (both sub sub >>| fun (a, b) -> a ^ " & " ^ b)
          ; (both sub sub >>| fun (a, b) -> a ^ " | " ^ b)
          ; (sub >>| fun a -> "!" ^ a)
          ; (sub >>| fun a -> "?" ^ a)
          ; (sub >>| fun a -> "(" ^ a ^ ")")
          ]))
  ;;

  let cond =
    let atom =
      union
        [ (both (of_list [ "="; "!="; ">="; ">"; "<="; "<"; "~" ]) ver_str
           >>| fun (op, v) -> op ^ " \"" ^ v ^ "\"")
        ; of_list
            [ ">= version"
            ; "= foo:version"
            ; "with-test"
            ; "with-doc"
            ; "build"
            ; "dev"
            ; "post"
            ]
        ; with_size filter_expr ~size:2
        ]
    in
    int_inclusive 0 3
    >>= fun k ->
    both (list_with_length atom ~length:k) (of_list [ " & "; " | "; " " ])
    >>| fun (parts, sep) -> String.concat ~sep parts
  ;;

  let pkg_formula =
    let item =
      both (both pkg_name bool) cond
      >>| fun ((p, has_c), c) ->
      if has_c then Printf.sprintf "%S {%s}" p c else Printf.sprintf "%S" p
    in
    int_inclusive 0 4
    >>= fun k ->
    both (list_with_length item ~length:k) (of_list [ `List; `Or; `Single ])
    >>| fun (items, form) ->
    match form, items with
    | `Single, x :: _ -> x
    | `Or, x :: y :: _ -> "[" ^ x ^ " | " ^ y ^ "]"
    | _ -> "[" ^ String.concat ~sep:" " items ^ "]"
  ;;

  let command =
    let arg =
      both
        (both
           (of_list [ {|"dune"|}; {|"build"|}; "name"; "jobs"; "prefix"; "make" ])
           bool)
        (with_size filter_expr ~size:1)
      >>| fun ((a, has_f), f) -> if has_f then a ^ " {" ^ f ^ "}" else a
    in
    int_inclusive 0 4
    >>= fun k ->
    both (list_with_length arg ~length:k) (both bool (with_size filter_expr ~size:1))
    >>| fun (args, (has_f, f)) ->
    let inner = "[" ^ String.concat ~sep:" " args ^ "]" in
    if has_f then inner ^ " {" ^ f ^ "}" else inner
  ;;

  let field =
    union
      [ pkg_name >>| Printf.sprintf "name: %S"
      ; ver_str >>| Printf.sprintf "version: %S"
      ; (str_val >>| fun s -> "synopsis: " ^ s)
      ; (str_val >>| fun s -> "description: " ^ s)
      ; (str_val >>| fun s -> "maintainer: [" ^ s ^ "]")
      ; (str_val >>| fun s -> "authors: [" ^ s ^ "]")
      ; (str_val >>| fun s -> "license: " ^ s)
      ; (of_list [ {|"tag1"|}; {|"flags:plugin"|}; {|"flags:compiler"|} ]
         >>| fun t -> "tags: [" ^ t ^ "]")
      ; (str_val >>| fun s -> "homepage: " ^ s)
      ; (str_val >>| fun s -> "doc: [" ^ s ^ "]")
      ; (str_val >>| fun s -> "bug-reports: " ^ s)
      ; (pkg_formula >>| fun f -> "depends: " ^ f)
      ; (pkg_formula >>| fun f -> "depopts: " ^ f)
      ; (pkg_formula >>| fun f -> "conflicts: " ^ f)
      ; pkg_name >>| Printf.sprintf "conflict-class: [%S]"
      ; (with_size filter_expr ~size:2 >>| fun f -> "available: " ^ f)
      ; (of_list
           [ "light-uninstall"
           ; "verbose"
           ; "plugin"
           ; "compiler"
           ; "conf"
           ; "avoid-version"
           ; "deprecated"
           ]
         >>| fun fl -> "flags: [" ^ fl ^ "]")
      ; of_list [ "="; "+="; "=+"; "=+="; ":="; "=:" ]
        >>| Printf.sprintf "setenv: [[FOO %s \"bar\"]]"
      ; (command >>| fun c -> "build: [" ^ c ^ "]")
      ; (command >>| fun c -> "run-test: [" ^ c ^ "]")
      ; (command >>| fun c -> "install: [" ^ c ^ "]")
      ; (command >>| fun c -> "remove: [" ^ c ^ "]")
      ; return {|substs: ["foo.in"]|}
      ; with_size filter_expr ~size:1 >>| Printf.sprintf "patches: [\"a.patch\" {%s}]"
      ; return {|build-env: [[BAR += "baz"]]|}
      ; (pkg_formula
         >>| fun f ->
         let inner =
           f
           |> String.chop_prefix_if_exists ~prefix:"["
           |> String.chop_suffix_if_exists ~suffix:"]"
         in
         "features: [feat {" ^ inner ^ "} {\"desc\"}]")
      ; return {|messages: ["msg" {os = "linux"}]|}
      ; return {|post-messages: ["post" {failure}]|}
      ; of_list
          [ {|depexts: [["libfoo"] {os-family = "debian"}]|}
          ; {|depexts: [[["debian"] ["libfoo"]]]|}
          ]
      ; return {|libraries: ["lib1" {true}]|}
      ; return {|syntax: ["syn1"]|}
      ; of_list
          [ {|dev-repo: "git+https://github.com/ocaml/dune.git"|}
          ; {|dev-repo: "git+https://github.com/ocaml/dune.git#main"|}
          ; {|dev-repo: "https://example.com/repo.git"|}
          ]
      ; return {|pin-depends: [["foo.1.0" "https://example.com/foo.tar.gz"]]|}
      ; return {|extra-files: [["a.patch" "md5=d41d8cd98f00b204e9800998ecf8427e"]]|}
      ; return {|x-maintenance-intent: ["(latest)"]|}
      ; of_list
          [ "url {\n\
            \  src: \"https://example.com/a.tar.gz\"\n\
            \  checksum: [\n\
            \    \
             \"sha256=e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855\"\n\
            \    \"md5=d41d8cd98f00b204e9800998ecf8427e\"\n\
            \  ]\n\
             }"
          ; "url {\n\
            \  archive: \"http://example.com/b.tar.gz\"\n\
            \  mirrors: [\"https://mirror.example.com/b.tar.gz\"]\n\
             }"
          ]
      ; of_list
          [ "extra-source \"b.patch\" {\n  src: \"https://example.com/b.patch\"\n}"
          ; "extra-source \"a.patch\" {\n  src: \"https://example.com/a.patch\"\n}"
          ]
      ]
  ;;

  let opam_file =
    both
      (of_list [ "2.0"; "1.2"; "2.0.1" ])
      (int_inclusive 0 6 >>= fun k -> list_with_length field ~length:k)
    >>| fun (ver, fields) ->
    Printf.sprintf "opam-version: %S\n%s\n" ver (String.concat ~sep:"\n" fields)
  ;;
end

let has_escaped_eol_indent s =
  let len = String.length s in
  let rec loop i =
    if i + 2 >= len
    then false
    else if Char.equal s.[i] '\\'
    then (
      let j =
        if Char.equal s.[i + 1] '\n'
        then i + 2
        else if Char.equal s.[i + 1] '\r' && i + 2 < len && Char.equal s.[i + 2] '\n'
        then i + 3
        else -1
      in
      if j >= 0 && j < len && (Char.equal s.[j] ' ' || Char.equal s.[j] '\t')
      then true
      else loop (i + 1))
    else loop (i + 1)
  in
  loop 0
;;

(* On syntax errors in files with opam-version > 2.1, OpamBaseParser returns a
   synthetic [header; # {}] sentinel whose header positions include leading
   whitespace before the ident/string (a quirk of its 3-token lookahead).
   On strings containing [\<eol><spaces>], OpamLexer calls [Lexing.new_line]
   after skipping indentation, shifting column numbers on that line.
   Compare sentinel/escaped-indent ASTs without those position quirks, and
   compare all other ASTs with full exact positions. *)
let strip_pos (v : OpamParserTypes.FullPos.value) =
  let open OpamParserTypes.FullPos in
  let np = OpamTypesBase.pos_null in
  let rec go v =
    let pelem =
      match v.pelem with
      | Bool _ | Int _ | String _ | Ident _ -> v.pelem
      | Relop (op, a, b) -> Relop ({ op with pos = np }, go a, go b)
      | Prefix_relop (op, a) -> Prefix_relop ({ op with pos = np }, go a)
      | Logop (op, a, b) -> Logop ({ op with pos = np }, go a, go b)
      | Pfxop (op, a) -> Pfxop ({ op with pos = np }, go a)
      | List l -> List { pos = np; pelem = List.map ~f:go l.pelem }
      | Group g -> Group { pos = np; pelem = List.map ~f:go g.pelem }
      | Option (a, l) -> Option (go a, { pos = np; pelem = List.map ~f:go l.pelem })
      | Env_binding (a, op, b) -> Env_binding (go a, { op with pos = np }, go b)
    in
    { pos = np; pelem }
  in
  go v
;;

let strip_opamfile_pos (f : OpamParserTypes.FullPos.opamfile) =
  let open OpamParserTypes.FullPos in
  let np = OpamTypesBase.pos_null in
  let rec go_item it =
    let pelem =
      match it.pelem with
      | Variable (k, v) -> Variable ({ k with pos = np }, strip_pos v)
      | Section s ->
        Section
          { section_kind = { s.section_kind with pos = np }
          ; section_name = Option.map s.section_name ~f:(fun n -> { n with pos = np })
          ; section_items =
              { pos = np; pelem = List.map ~f:go_item s.section_items.pelem }
          }
    in
    { pos = np; pelem }
  in
  { f with file_contents = List.map ~f:go_item f.file_contents }
;;

let opamfile_equal_modulo_quirks
      s
      (a : OpamParserTypes.FullPos.opamfile)
      (b : OpamParserTypes.FullPos.opamfile)
  =
  if Stdlib.( = ) a b
  then true
  else if has_escaped_eol_indent s
  then Stdlib.( = ) (strip_opamfile_pos a) (strip_opamfile_pos b)
  else (
    match a.file_contents, b.file_contents with
    | ( [ { pelem = Variable ({ pelem = "opam-version"; _ }, { pelem = String v1; _ }); _ }
        ; { pelem = Section { section_kind = { pelem = "#"; _ }; _ }; _ }
        ]
      , [ { pelem = Variable ({ pelem = "opam-version"; _ }, { pelem = String v2; _ })
          ; _
          }
        ; { pelem = Section { section_kind = { pelem = "#"; _ }; _ }; _ }
        ] ) -> String.equal a.file_name b.file_name && String.equal v1 v2
    | _ -> false)
;;

let%quick_test
    ("syntax parser matches OpamBaseParser on structured files"
     [@config quick_test_config])
  =
  fun (s : (string[@generator Gen_syntax.file])) ->
  let filename = "test.opam" in
  match old_parse_file ~filename s, new_parse_file ~filename s with
  | Ok old_ast, Ok new_ast ->
    if not (opamfile_equal_modulo_quirks s old_ast new_ast)
    then
      Printf.ksprintf
        failwith
        "AST mismatch on %S\nold: %s\nnew: %s"
        s
        (OpamPrinter.FullPos.opamfile old_ast)
        (OpamPrinter.FullPos.opamfile new_ast)
  | Error _, Error _ -> ()
  | Ok _, Error err ->
    Printf.ksprintf failwith "New parser rejected valid input %S: %s" s err
  | Error err, Ok _ ->
    Printf.ksprintf failwith "New parser accepted invalid input %S (old err: %s)" s err
;;

let%quick_test
    ("value parser matches OpamBaseParser.value on structured values"
     [@config quick_test_config])
  =
  fun (s : (string[@generator Gen_syntax.value])) ->
  match old_parse_value s, new_parse_value s with
  | Ok old_v, Ok new_v ->
    let ok =
      if has_escaped_eol_indent s
      then
        String.equal (OpamPrinter.FullPos.value old_v) (OpamPrinter.FullPos.value new_v)
      else Stdlib.( = ) old_v new_v
    in
    if not ok
    then
      Printf.ksprintf
        failwith
        "Value AST mismatch on %S\nold: %s\nnew: %s"
        s
        (OpamPrinter.FullPos.value old_v)
        (OpamPrinter.FullPos.value new_v)
  | Error _, Error _ -> ()
  | Ok _, Error err ->
    Printf.ksprintf failwith "New value parser rejected valid input %S: %s" s err
  | Error err, Ok _ ->
    Printf.ksprintf
      failwith
      "New value parser accepted invalid input %S (old err: %s)"
      s
      err
;;

let%quick_test
    ("syntax parser matches OpamBaseParser on random token soup"
     [@config quick_test_config])
  =
  fun (s : (string[@generator Gen_fuzz.fuzz_string])) ->
  let filename = "fuzz.opam" in
  match old_parse_file ~filename s, new_parse_file ~filename s with
  | Ok old_ast, Ok new_ast ->
    if not (opamfile_equal_modulo_quirks s old_ast new_ast)
    then
      Printf.ksprintf
        failwith
        "Fuzz AST mismatch on %S\nold: %s\nnew: %s"
        s
        (OpamPrinter.FullPos.opamfile old_ast)
        (OpamPrinter.FullPos.opamfile new_ast)
  | Error _, Error _ -> ()
  | Ok _, Error err ->
    Printf.ksprintf failwith "New parser rejected fuzz input %S: %s" s err
  | Error err, Ok _ ->
    Printf.ksprintf failwith "New parser accepted fuzz input %S (old err: %s)" s err
;;

let%quick_test
    ("syntax parser matches OpamBaseParser on arbitrary strings"
     [@config quick_test_config])
  =
  fun (s : string) ->
  let filename = "arb.opam" in
  match old_parse_file ~filename s, new_parse_file ~filename s with
  | Ok old_ast, Ok new_ast ->
    if not (opamfile_equal_modulo_quirks s old_ast new_ast)
    then Printf.ksprintf failwith "Arbitrary string AST mismatch on %S" s
  | Error _, Error _ -> ()
  | Ok _, Error err ->
    Printf.ksprintf failwith "New parser rejected arbitrary string %S: %s" s err
  | Error err, Ok _ ->
    Printf.ksprintf failwith "New parser accepted arbitrary string %S (old err: %s)" s err
;;

let%quick_test
    ("direct OpamFile.OPAM.t parser matches OpamPp on structured opam files"
     [@config quick_test_config])
  =
  fun (s : (string[@generator Gen_opam.opam_file])) ->
  let filename = "/pkg.opam" in
  match old_parse_opam ~filename s, new_parse_opam ~filename s with
  | Ok old_o, Ok new_o ->
    let norm o =
      let has_errs = not (List.is_empty (OpamFile.OPAM.format_errors o)) in
      let o = OpamFile.OPAM.with_format_errors [] o in
      o, has_errs
    in
    let old_n, old_has_err = norm old_o in
    let new_n, new_has_err = norm new_o in
    if (not (OpamFile.OPAM.equal old_n new_n)) || Bool.(old_has_err <> new_has_err)
    then
      Printf.ksprintf
        failwith
        "OPAM mismatch on %S (old_has_err=%b, new_has_err=%b, ext_eq=%b, url_eq=%b, \
         dep_eq=%b, feat_eq=%b)"
        s
        old_has_err
        new_has_err
        (Stdlib.( = ) (OpamFile.OPAM.extensions old_n) (OpamFile.OPAM.extensions new_n))
        (Stdlib.( = ) (OpamFile.OPAM.url old_n) (OpamFile.OPAM.url new_n))
        (Stdlib.( = ) (OpamFile.OPAM.depends old_n) (OpamFile.OPAM.depends new_n))
        (Stdlib.( = ) (OpamFile.OPAM.features old_n) (OpamFile.OPAM.features new_n))
  | Error _, Error _ -> ()
  | Ok _, Error _ ->
    Printf.ksprintf failwith "New OPAM parser rejected valid opam file %S" s
  | Error _, Ok _ ->
    Printf.ksprintf failwith "New OPAM parser accepted invalid opam file %S" s
;;

let%quick_test
    ("direct OpamFile.OPAM.t parser matches OpamPp on random token soup"
     [@config quick_test_config])
  =
  fun (s : (string[@generator Gen_fuzz.fuzz_string])) ->
  let filename = "/fuzz.opam" in
  match old_parse_opam ~filename s, new_parse_opam ~filename s with
  | Ok old_o, Ok new_o ->
    let old_n = OpamFile.OPAM.with_format_errors [] old_o in
    let new_n = OpamFile.OPAM.with_format_errors [] new_o in
    if not (OpamFile.OPAM.equal old_n new_n)
    then Printf.ksprintf failwith "OPAM fuzz mismatch on %S" s
  | Error _, Error _ -> ()
  | Ok _, Error _ -> Printf.ksprintf failwith "New OPAM parser rejected fuzz input %S" s
  | Error _, Ok _ -> Printf.ksprintf failwith "New OPAM parser accepted fuzz input %S" s
;;
