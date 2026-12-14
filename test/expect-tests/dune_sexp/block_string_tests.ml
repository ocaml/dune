open Stdune

let () = Dune_tests_common.init ()
let parse_csts input = Dune_sexp.Parser.parse_string ~fname:"test" ~mode:Cst input

let print_csts input =
  List.iter (parse_csts input) ~f:(fun cst ->
    print_endline (Dune_sexp.Cst.to_dyn cst |> Dyn.to_string))
;;

let print_abstract_csts input =
  List.iter (parse_csts input) ~f:(fun cst ->
    match Dune_sexp.Cst.abstract cst with
    | None -> print_endline "None"
    | Some ast ->
      let sexp = Dune_sexp.Ast.remove_locs ast in
      print_endline (Dune_sexp.to_dyn sexp |> Dyn.to_string))
;;

let%expect_test "parse: basic block string" =
  let input =
    {|"\| hello
"\| world
|}
  in
  print_csts input;
  [%expect
    {|
    Quoted_string "hello\n\
                   world\n\
                   "
    |}]
;;

let%expect_test "parse: block string in list" =
  let input =
    {|(echo "\| hello
      "\| world
)|}
  in
  print_csts input;
  [%expect
    {|
    List [ Atom (A "echo"); Quoted_string "hello\n\
                                           world\n\
                                           " ]
    |}]
;;

let%expect_test "parse: mixed block kinds (escaped and raw)" =
  let input =
    {|"\| first
"\> second
"\| third
|}
  in
  print_csts input;
  [%expect
    {|
    Quoted_string "first\n\
                   second\n\
                   third\n\
                   "
    |}]
;;

let%expect_test "parse: empty block string" =
  let input =
    {|"\|
|}
  in
  print_csts input;
  [%expect
    {|
    Quoted_string "\n\
                   "
    |}]
;;

let%expect_test "parse: block string with pform" =
  let input =
    {|"\| hello %{name}
"\| world
|}
  in
  print_csts input;
  [%expect
    {|
    Template
      { quoted = true
      ; parts =
          [ Text "hello "
          ; Pform { name = "name"; payload = None }
          ; Text "\n\
                  world\n\
                  "
          ]
      }
    |}]
;;

let%expect_test "parse: \\n escape in escaped block string" =
  let input =
    {|"\| line one\nline two
|}
  in
  print_csts input;
  [%expect
    {|
    Quoted_string "line one\n\
                   line two\n\
                   "
    |}]
;;

let%expect_test "parse: raw block string preserves backslash-n literal" =
  let input =
    {|"\> echo \n something
|}
  in
  print_csts input;
  [%expect
    {|
    Quoted_string "echo \\n something\n\
                   "
    |}]
;;

let%expect_test "parse: pform-like text in raw block string" =
  print_csts
    {|"\> %{name}
|};
  [%expect
    {|
    Quoted_string "%{name}\n\
                   "
    |}]
;;

let%expect_test "abstract: block string without pforms" =
  let input =
    {|"\| hello world
|}
  in
  print_abstract_csts input;
  [%expect
    {|
    "hello world\n\
     "
    |}]
;;

let%expect_test "abstract: block string with pform" =
  let input =
    {|"\| hello %{name}
|}
  in
  print_abstract_csts input;
  [%expect {| template "\"hello %{name}\\n\"" |}]
;;

let%expect_test "parse: quoted string after a lexing error in a block string" =
  (match
     Dune_sexp.Parser.parse_string
       ~fname:"test"
       ~mode:Many
       {|"\| a
"\|b
|}
   with
   | _ -> print_endline "parsed"
   | exception User_error.E _ -> print_endline "error");
  Dune_sexp.Parser.parse_string ~fname:"test" ~mode:Many {|"foo"|}
  |> List.iter ~f:(fun ast ->
    print_endline (Dune_sexp.Ast.remove_locs ast |> Dune_sexp.to_dyn |> Dyn.to_string));
  [%expect
    {|
    error
    "foo"
    |}]
;;
