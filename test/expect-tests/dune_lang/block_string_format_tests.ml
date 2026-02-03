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
   whitespace inside a block line is part of its value. Carriage returns are
   shown as <CR>. *)
let test version input =
  let formatted = Dune_lang.Format.format_string ~version input in
  print_string (String.concat ~sep:"<CR>" (String.split formatted ~on:'\r'));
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
  [%expect
    {|
    "\| hello
    "\| world
    |}]
;;

let%expect_test "mixed raw and escaped lines" =
  test
    (3, 26)
    {|"\> first
"\| second
|};
  [%expect
    {|
    "\> first
    "\| second
    |}]
;;

let%expect_test "empty block string" =
  test
    (3, 26)
    {|"\|
|};
  [%expect {| "\| |}]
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
  [%expect
    {|
    "\> first
    "\>
    "\> third
    |}]
;;

let%expect_test "pforms and escaped pforms in an escaped line" =
  test
    (3, 26)
    {|"\| %{x} and \%{y}
|};
  [%expect {| "\| %{x} and \%{y} |}]
;;

let%expect_test "pform-like text in a raw line" =
  test
    (3, 26)
    {|"\> %{x}
|};
  [%expect {| "\> %{x} |}]
;;

let%expect_test "\\n escape in an escaped line" =
  test
    (3, 26)
    {|"\| one\ntwo
|};
  [%expect {| "\| one\ntwo |}]
;;

let%expect_test "backslashes in a raw line" =
  test
    (3, 26)
    {|"\> echo \n \\ something
|};
  [%expect {| "\> echo \n \\ something |}]
;;

let%expect_test "double quotes" =
  test
    (3, 26)
    {|"\| say "hi" \\"
"\> raw "quote"
|};
  [%expect
    {|
    "\| say "hi" \\"
    "\> raw "quote"
    |}]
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
  [%expect
    {|
    "\| %{x}\
    "\> literal
    |}]
;;

let%expect_test "line continuation from an empty line into a raw line" =
  test
    (3, 26)
    {|"\| \
"\> literal
|};
  [%expect
    {|
    "\| \
    "\> literal
    |}]
;;

let%expect_test "CRLF line endings" =
  test (3, 26) "\"\\> %{x}\r\n";
  [%expect {| "\> %{x}<CR> |}]
;;

let%expect_test "block string followed by another list element" =
  test
    (3, 26)
    {|(items "\| first
"\| second
tail)|};
  [%expect
    {|
    (items
     "\| first
     "\| second
     tail)
    |}]
;;

let%expect_test "adjacent block strings" =
  test
    (3, 26)
    {|(items "\| first

"\> second
)|};
  [%expect
    {|
    (items
     "\| first

     "\> second
     )
    |}]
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
     "\| one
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
  [%expect
    {|
    (("\| value
      "\> next
      ))
    |}]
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
      (c
       "\> x
       "\> y
       )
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
    "\| top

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
    "\| first

    "\> second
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
  [%expect
    {|
    "\> foo
    "\| bar
    |}]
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
  [%expect {| "\| \x41\065 \"q\" \010\x0a \t\\ \%{x} |}]
;;

let%expect_test "carriage returns in block lines" =
  test (3, 26) "(a \"\\> one\rtwo\n)";
  test (3, 26) "(a \"\\> crlf\r\n\"\\| esc\\\r\n\"\\> tail\r\n)";
  [%expect
    {|
    (a
     "\> one<CR>two
     )
    (a
     "\> crlf<CR>
     "\| esc\<CR>
     "\> tail<CR>
     )
    |}]
;;

let%expect_test "block lines ending in a line continuation" =
  test (3, 26) "(a \"\\| foo\\\n \"\\| bar\\\n b)";
  test (3, 26) "(a \"\\| foo\\\n\n \"\\| bar\n)";
  [%expect
    {|
    (a
     "\| foo\
     "\| bar\
     b)
    (a
     "\| foo\

     "\| bar
     )
    |}]
;;

let%expect_test "empty, blank and tab-indented lines" =
  test (3, 26) "(a \"\\|\n\"\\> \n\"\\| \tx\t\n)";
  [%expect
    {|
    (a
     "\|
     "\>
     "\| 	x
     )
    |}]
;;

let%expect_test "block string as the first list element" =
  test (3, 26) "(\"\\| one\n b)";
  [%expect
    {|
    ("\| one
     b)
    |}]
;;

let%expect_test "multi-line block string cut off by the end of input" =
  test (3, 26) "\"\\| a\n\"\\| %{dep:b}";
  [%expect {| "a\n%{dep:b}" |}]
;;

let%expect_test "comment between block strings" =
  test (3, 26) "(a \"\\| one\n; c\n\"\\> two\n)";
  [%expect
    {|
    (a
     "\| one
     ; c
     "\> two
     )
    |}]
;;
