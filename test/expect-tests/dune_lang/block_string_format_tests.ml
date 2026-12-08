open Stdune

let () = Dune_tests_common.init ()

let parsed_value input =
  Dune_sexp.Parser.parse_string ~fname:"test" ~mode:Many input
  |> List.map ~f:Dune_sexp.Ast.remove_locs
  |> Dyn.list Dune_sexp.to_dyn
  |> Dyn.to_string
;;

(* Print the formatted input, and report if formatting changes the parsed
   value, leaves trailing whitespace, or is not idempotent. Expect blocks
   ignore blank lines and trailing whitespace, so check them here. *)
let test version input =
  let formatted = Dune_lang.Format.format_string ~version input in
  print_string formatted;
  if not (String.equal (parsed_value input) (parsed_value formatted))
  then print_endline "Error: formatting changed the parsed value";
  if List.exists (String.split_lines formatted) ~f:(String.ends_with ~suffix:" ")
  then print_endline "Error: trailing whitespace";
  let reformatted = Dune_lang.Format.format_string ~version formatted in
  if not (String.equal formatted reformatted)
  then Printf.printf "Error: formatting is not idempotent:\n%s" reformatted
;;

let%expect_test "escaped lines" =
  test
    (3, 26)
    {|"\| hello
"\| world
|};
  [%expect {| "hello\nworld\n" |}]
;;

let%expect_test "mixed raw and escaped lines" =
  test
    (3, 26)
    {|"\> first
"\| second
|};
  [%expect {| "first\nsecond\n" |}]
;;

let%expect_test "empty block string" =
  test
    (3, 26)
    {|"\|
|};
  [%expect {| "\n" |}]
;;

let%expect_test "empty block string without a final newline" =
  test (3, 26) {|"\||};
  [%expect {| "" |}]
;;

let%expect_test "empty raw line" =
  test
    (3, 26)
    {|"\> first
"\>
"\> third
|};
  [%expect {| "first\n\nthird\n" |}]
;;

let%expect_test "pforms and escaped pforms in an escaped line" =
  test
    (3, 26)
    {|"\| %{x} and \%{y}
|};
  [%expect {| "%{x} and \%{y}\n" |}]
;;

let%expect_test "pform-like text in a raw line" =
  test
    (3, 26)
    {|"\> %{x}
|};
  [%expect {| "\%{x}\n" |}]
;;

let%expect_test "\\n escape in an escaped line" =
  test
    (3, 26)
    {|"\| one\ntwo
|};
  [%expect {| "one\ntwo\n" |}]
;;

let%expect_test "backslashes in a raw line" =
  test
    (3, 26)
    {|"\> echo \n \\ something
|};
  [%expect {| "echo \\n \\\\ something\n" |}]
;;

let%expect_test "double quotes" =
  test
    (3, 26)
    {|"\| say "hi" \\"
"\> raw "quote"
|};
  [%expect {| "say \"hi\" \\\"\nraw \"quote\"\n" |}]
;;

let%expect_test "no final newline" =
  test (3, 26) {|"\| value|};
  [%expect {| "value" |}]
;;

let%expect_test "line continuation into a raw line" =
  test
    (3, 26)
    {|"\| %{x}\
"\> literal
|};
  [%expect {| "%{x}literal\n" |}]
;;

let%expect_test "line continuation from an empty line into a raw line" =
  test
    (3, 26)
    {|"\| \
"\> literal
|};
  [%expect {| "literal\n" |}]
;;

let%expect_test "CRLF line endings" =
  test (3, 26) "\"\\> %{x}\r\n";
  [%expect {| "\%{x}\r\n" |}]
;;

let%expect_test "block string followed by another list element" =
  test
    (3, 26)
    {|(items "\| first
"\| second
tail)|};
  [%expect {| (items "first\nsecond\n" tail) |}]
;;

let%expect_test "adjacent block strings" =
  test
    (3, 26)
    {|(items "\| first

"\> second
)|};
  [%expect {| (items "first\n" "second\n") |}]
;;

let%expect_test "comment after a block string" =
  test
    (3, 26)
    {|(a "\| one
 ; comment
 b)|};
  [%expect
    {|
    (a
     "one\n"
     ; comment
     b)
    |}]
;;

let%expect_test "block string in nested singleton lists" =
  test
    (3, 26)
    {|(("\| value
"\> next
))|};
  [%expect {| (("value\nnext\n")) |}]
;;

let%expect_test "block string in nested lists with siblings" =
  test
    (3, 26)
    {|(a (b (c "\> x
         "\> y
) d) e)|};
  [%expect
    {|
    (a
     (b
      (c "x\ny\n")
      d)
     e)
    |}]
;;

let%expect_test "top-level block string followed by a list" =
  test
    (3, 26)
    {|"\| top
(x y)
|};
  [%expect
    {|
    "top\n"

    (x y)
    |}]
;;

let%expect_test "adjacent top-level block strings" =
  test
    (3, 26)
    {|"\| first

"\> second
|};
  [%expect
    {|
    "first\n"

    "second\n"
    |}]
;;

let%expect_test "dune lang 3.25" =
  test
    (3, 25)
    {|(echo "\| %{x}
      "\> %{y}
)|};
  [%expect {| (echo "%{x}\n\%{y}\n") |}]
;;
