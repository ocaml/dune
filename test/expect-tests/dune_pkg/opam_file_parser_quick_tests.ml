open Base
open Base_quickcheck.Export
module Parser = Dune_pkg.Opam_file_parser
module OpamFile = Dune_pkg.OpamFile
module OpamParserTypes = Dune_pkg.OpamParserTypes
module OpamPp = Dune_pkg.OpamPp
module OpamPrinter = Dune_pkg.OpamPrinter
module OpamTypesBase = Dune_pkg.OpamTypesBase

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 500
  ; sizes = Sequence.cycle_list_exn (List.init 10 ~f:Fn.id)
  }
;;

let parse_file ~filename s =
  try Ok (Parser.parse ~filename s) with
  | Parser.Parse_error (_, msg) -> Error msg
  | Failure msg -> Error msg
;;

let parse_value s =
  try Ok (Parser.parse_value ~filename:"<test>" s) with
  | Parser.Parse_error (_, msg) -> Error msg
  | Failure msg -> Error msg
;;

let parse_opam ~filename s =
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

let rec value_has_newline (v : OpamParserTypes.FullPos.value) =
  match v.pelem with
  | String s -> String.contains s '\n'
  | Bool _ | Int _ | Ident _ -> false
  | Relop (_, a, b) | Logop (_, a, b) | Env_binding (a, _, b) ->
    value_has_newline a || value_has_newline b
  | Prefix_relop (_, a) | Pfxop (_, a) -> value_has_newline a
  | List l | Group l -> List.exists l.pelem ~f:value_has_newline
  | Option (a, l) -> value_has_newline a || List.exists l.pelem ~f:value_has_newline
;;

let rec item_has_newline (it : OpamParserTypes.FullPos.opamfile_item) =
  match it.pelem with
  | Variable (_, v) -> value_has_newline v
  | Section s ->
    Option.exists s.section_name ~f:(fun n -> String.contains n.pelem '\n')
    || List.exists s.section_items.pelem ~f:item_has_newline
;;

let file_has_newline (f : OpamParserTypes.FullPos.opamfile) =
  List.exists f.file_contents ~f:item_has_newline
;;

let normalize_opam opam =
  let extensions = Stdune.String.Map.map (OpamFile.OPAM.extensions opam) ~f:strip_pos in
  opam |> OpamFile.OPAM.with_format_errors [] |> OpamFile.OPAM.with_extensions extensions
;;

let check_file_roundtrip ~filename s =
  match parse_file ~filename s with
  | Error _ -> ()
  | Ok ast ->
    (match OpamPrinter.FullPos.opamfile ast with
     | exception Invalid_argument _ -> ()
     | printed ->
       (match parse_file ~filename printed with
        | Error err ->
          Printf.ksprintf
            failwith
            "Reparsing printed opam file failed on %S\nprinted:\n%s\nerr: %s"
            s
            printed
            err
        | Ok ast2 ->
          let printed2 = OpamPrinter.FullPos.opamfile ast2 in
          (match parse_file ~filename printed2 with
           | Error err ->
             Printf.ksprintf
               failwith
               "Reparsing printed2 failed on %S\nprinted2:\n%s\nerr: %s"
               s
               printed2
               err
           | Ok ast3 ->
             if
               (not (file_has_newline ast))
               && not (Stdlib.( = ) (strip_opamfile_pos ast2) (strip_opamfile_pos ast3))
             then
               Printf.ksprintf
                 failwith
                 "Round-trip AST not idempotent on %S\nprinted1:\n%s\nprinted2:\n%s"
                 s
                 printed
                 printed2)))
;;

let%quick_test
    ("syntax parser round-trips through OpamPrinter on structured files"
     [@config quick_test_config])
  =
  fun (s : (string[@generator Gen_syntax.file])) ->
  check_file_roundtrip ~filename:"test.opam" s
;;

let%quick_test
    ("value parser round-trips through OpamPrinter on structured values"
     [@config quick_test_config])
  =
  fun (s : (string[@generator Gen_syntax.value])) ->
  match parse_value s with
  | Error _ -> ()
  | Ok v ->
    let printed = OpamPrinter.FullPos.value v in
    (match parse_value printed with
     | Error err ->
       Printf.ksprintf
         failwith
         "Reparsing printed value failed on %S\nprinted: %s\nerr: %s"
         s
         printed
         err
     | Ok v2 ->
       let printed2 = OpamPrinter.FullPos.value v2 in
       if (not (value_has_newline v)) && not (String.equal printed printed2)
       then
         Printf.ksprintf
           failwith
           "Round-trip value not idempotent on %S\nprinted1: %s\nprinted2: %s"
           s
           printed
           printed2;
       (match parse_value printed2 with
        | Error err ->
          Printf.ksprintf
            failwith
            "Reparsing printed2 value failed on %S\nprinted2: %s\nerr: %s"
            s
            printed2
            err
        | Ok v3 ->
          if
            (not (value_has_newline v))
            && not (Stdlib.( = ) (strip_pos v2) (strip_pos v3))
          then
            Printf.ksprintf
              failwith
              "Round-trip value AST not idempotent on %S\nprinted1: %s\nprinted2: %s"
              s
              printed
              printed2))
;;

let%quick_test
    ("syntax parser handles random token soup without crashing"
     [@config quick_test_config])
  =
  fun (s : (string[@generator Gen_fuzz.fuzz_string])) ->
  check_file_roundtrip ~filename:"fuzz.opam" s
;;

let%quick_test
    ("syntax parser handles arbitrary strings without crashing"
     [@config quick_test_config])
  =
  fun (s : string) -> check_file_roundtrip ~filename:"arb.opam" s
;;

let%quick_test
    ("direct OpamFile.OPAM.t parser agrees across OpamPrinter round-trip"
     [@config quick_test_config])
  =
  fun (s : (string[@generator Gen_opam.opam_file])) ->
  let filename = "/pkg.opam" in
  match parse_opam ~filename s, parse_file ~filename s with
  | Ok _opam1, Ok ast when not (file_has_newline ast) ->
    (match OpamPrinter.FullPos.opamfile ast with
     | exception Invalid_argument _ -> ()
     | printed ->
       (match parse_opam ~filename printed, parse_file ~filename printed with
        | Error _, _ | _, Error _ ->
          Printf.ksprintf
            failwith
            "Direct OPAM parser rejected printed file for %S\nprinted:\n%s"
            s
            printed
        | Ok opam2, Ok ast2 ->
          let printed2 = OpamPrinter.FullPos.opamfile ast2 in
          (match parse_opam ~filename printed2 with
           | Error _ ->
             Printf.ksprintf
               failwith
               "Direct OPAM parser rejected printed2 file for %S\nprinted2:\n%s"
               s
               printed2
           | Ok opam3 ->
             let n2 = normalize_opam opam2 in
             let n3 = normalize_opam opam3 in
             if not (OpamFile.OPAM.equal n2 n3)
             then
               Printf.ksprintf
                 failwith
                 "Direct OPAM round-trip mismatch on %S\nprinted1:\n%s\nprinted2:\n%s"
                 s
                 printed
                 printed2)))
  | _ -> ()
;;

let%quick_test
    ("direct OpamFile.OPAM.t parser handles random token soup without crashing"
     [@config quick_test_config])
  =
  fun (s : (string[@generator Gen_fuzz.fuzz_string])) ->
  ignore (parse_opam ~filename:"/fuzz.opam" s)
;;
