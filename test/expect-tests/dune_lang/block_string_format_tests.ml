open Stdune

let () = Dune_tests_common.init ()

let parsed_value input =
  Dune_sexp.Parser.parse_string ~fname:"test" ~mode:Many input
  |> List.map ~f:Dune_sexp.Ast.remove_locs
  |> Dyn.list Dune_sexp.to_dyn
  |> Dyn.to_string
;;

(* Print the formatted input, and report if formatting changes the parsed
   value, is not idempotent, or adds whitespace that expect blocks would hide:
   whitespace-only lines, or anything but a single final newline. Trailing
   whitespace inside a block line is part of its value. *)
let test version input =
  let formatted = Dune_lang.Format.format_string ~version input in
  print_string formatted;
  if not (String.equal (parsed_value input) (parsed_value formatted))
  then print_endline "Error: formatting changed the parsed value";
  if
    List.exists (String.split_lines formatted) ~f:(fun line ->
      (not (String.is_empty line)) && String.for_all line ~f:(Char.equal ' '))
  then print_endline "Error: whitespace-only line";
  if
    (not (String.ends_with ~suffix:"\n" formatted))
    || String.ends_with ~suffix:"\n\n" formatted
  then print_endline "Error: output does not end in a single newline";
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

let%expect_test "trailing spaces in block lines" =
  test (3, 26) "\"\\> foo  \n\"\\| bar \n";
  [%expect {| "foo  \nbar \n" |}]
;;

let%expect_test "nested singleton lists without block strings" =
  test (2, 7) "(x (((a b) (c d))))";
  test (3, 25) "(x (((a b) (c d))))";
  test (3, 26) "(x (((a b) (c d))))";
  [%expect
    {|
    (x (((a b) (c d))))
    (x (((a b) (c d))))
    (x (((a b) (c d))))
    |}]
;;

let%expect_test "long nested singleton list before 2.8" =
  test
    (2, 7)
    "((((a b c d e f g h i j k l m n o p q r s t u v w x y z a b c d e f g h i j k l m n \
     o p q r s t u v w x y z))))";
  [%expect
    {|
    ((((a
        b
        c
        d
        e
        f
        g
        h
        i
        j
        k
        l
        m
        n
        o
        p
        q
        r
        s
        t
        u
        v
        w
        x
        y
        z
        a
        b
        c
        d
        e
        f
        g
        h
        i
        j
        k
        l
        m
        n
        o
        p
        q
        r
        s
        t
        u
        v
        w
        x
        y
        z))))
    |}]
;;

let%expect_test "comment in a nested singleton list" =
  test
    (3, 26)
    {|(a ((b ; c
 d)))|};
  [%expect {| (a ((b d))) |}]
;;

let%expect_test "escapes in an escaped line" =
  test (3, 26) "\"\\| \\x41\\065 \\\"q\\\" \\010\\x0a \\t\\\\ \\%{x}\n";
  [%expect {| "AA \"q\" \n\n \t\\ \%{x}\n" |}]
;;

let%expect_test "carriage returns in block lines" =
  test (3, 26) "(a \"\\> one\rtwo\n)";
  test (3, 26) "(a \"\\> crlf\r\n\"\\| esc\\\r\n\"\\> tail\r\n)";
  [%expect
    {|
    (a "one\rtwo\n")
    (a "crlf\r\nesctail\r\n")
    |}]
;;

let%expect_test "block lines ending in a line continuation" =
  test (3, 26) "(a \"\\| foo\\\n \"\\| bar\\\n b)";
  test (3, 26) "(a \"\\| foo\\\n\n \"\\| bar\n)";
  [%expect
    {|
    (a "foobar" b)
    (a "foo" "bar\n")
    |}]
;;

let%expect_test "empty, blank and tab-indented lines" =
  test (3, 26) "(a \"\\|\n\"\\> \n\"\\| \tx\t\n)";
  [%expect {| (a "\n\n\tx\t\n") |}]
;;
