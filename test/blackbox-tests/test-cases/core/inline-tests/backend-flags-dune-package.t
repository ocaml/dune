Ordered_set_lang.Unexpanded.encode is used to serialize inline_tests.backend
flags into installed dune-package files. Special atoms (":standard", ":foo",
"\\") and the first element of a parenthesized sub-list (when it does not start
with '-' or ':') must remain quoted so the installed dune-package parses back
with the same meaning.

  $ setup() {
  >   name=$1
  >   flags=$2
  >   mkdir -p "backend_$name" "consumer_$name"
  >   cat >"backend_$name/dune-project" <<EOF
  > (lang dune 3.16)
  > (package (name "backend_$name"))
  > EOF
  >   touch "backend_$name/backend_$name.ml"
  >   cat >"backend_$name/dune" <<EOF
  > (library
  >  (public_name "backend_$name")
  >  (inline_tests.backend
  >   (flags $flags)
  >   (generate_runner
  >    (echo "let () = Printf.printf \"args: [%s]\\\\n\" (String.concat \"; \" (List.tl (Array.to_list Sys.argv)))"))))
  > EOF
  >   cat >"consumer_$name/dune-project" <<EOF
  > (lang dune 3.16)
  > EOF
  >   echo "let x = 1" >"consumer_$name/foo.ml"
  >   cat >"consumer_$name/dune" <<EOF
  > (library
  >  (name foo)
  >  (inline_tests
  >   (modes byte)
  >   (backend "backend_$name")))
  > EOF
  > }

  $ test_backend() {
  >   name=$1
  >   dune build @install --root "backend_$name"
  >   grep '(flags ' \
  >     "backend_$name/_build/install/default/lib/backend_$name/dune-package"
  >   OCAMLPATH="$PWD/backend_$name/_build/install/default/lib" \
  >     dune runtest --root "consumer_$name"
  > }

1. Parenthesized sub-list starting with an atom that does not begin with '-' or
':':

  $ setup diff '("foo" bar \ bar)'
  $ test_backend diff
    (flags ((foo bar) \ (bar)))
  Entering directory 'consumer_diff'
  File "$TESTCASE_ROOT/backend_diff/_build/install/default/lib/backend_diff/dune-package", line 30, characters 11-14:
  30 |   (flags ((foo bar) \ (bar)))
                  ^^^
  Error: This atom must be quoted because it is the first element of a list and
  doesn't start with - or:
  -> required by _build/default/.foo.inline-tests/inline-test-runner.bc
  -> required by alias runtest-foo in dune:3
  -> required by alias runtest in dune:1
  Leaving directory 'consumer_diff'
  [1]

2. Quoted ":foo" atom:

  $ setup colon '":foo"'
  $ test_backend colon
    (flags :foo)
  Entering directory 'consumer_colon'
  File "$TESTCASE_ROOT/backend_colon/_build/install/default/lib/backend_colon/dune-package", line 30, characters 9-13:
  30 |   (flags :foo)
                ^^^^
  Error: undefined symbol :foo
  -> required by _build/default/.foo.inline-tests/inline-test-runner.bc
  -> required by alias runtest-foo in dune:3
  -> required by alias runtest in dune:1
  Leaving directory 'consumer_colon'
  [1]

3. Quoted "\\" atom:

  $ setup backslash '"\\"'
  $ test_backend backslash
    (flags \)
  Entering directory 'consumer_backslash'
  args: []
  Leaving directory 'consumer_backslash'

4. Literal ":standard" must stay quoted so it is not re-interpreted as the
:standard placeholder when the installed dune-package is loaded:

  $ setup standard '":standard"'
  $ test_backend standard
    (flags :standard)
  Entering directory 'consumer_standard'
  args: []
  Leaving directory 'consumer_standard'
