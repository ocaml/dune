Changing the input must replace a read-only promoted target, even on Windows.

  $ make_dune_project 3.26
  $ cat > dune <<'EOF'
  > (rule
  >  (mode promote)
  >  (action (copy input generated)))
  > EOF
  $ echo first > input
  $ dune build generated
  $ cat generated
  first

Use native permissions so the file has the read-only attribute on Windows.

  $ echo 'Unix.chmod "generated" 0o444' > readonly.ml
  $ ocaml -I +unix unix.cma readonly.ml
  $ echo second > input

CR: On Windows before OCaml 5.6, Unix.rename fails on a read-only destination.

  $ case "$(ocamlc -config-var os_type):$(ocamlc -version)" in
  >   Win32:4.*|Win32:5.[0-5].*)
  >     dune build generated 2>err
  >     test $? = 1 && grep -q 'rename.*Permission denied' err &&
  >       test "$(cat generated)" = first ;;
  >   *) dune build generated && test "$(cat generated)" = second ;;
  > esac
