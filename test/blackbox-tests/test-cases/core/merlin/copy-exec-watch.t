Starting a long-lived program under dune exec --watch must not postpone
publication of the copy# mappings used to build it.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ cat > dune <<EOF
  > (executable (name foo))
  > (rule (action (copy# input.txt foo.ml)))
  > EOF
  $ cat > input.txt <<'EOF'
  > let () =
  >   print_endline "ready";
  >   ignore (Sys.command "dune_cmd wait-for-file-to-appear _build/release")
  > EOF
  $ dune build .merlin-conf/exe-foo
  $ test ! -f _build/default/foo.ml
  $ dune exec --watch ./foo.exe > .#dune-output 2>&1 &
  $ DUNE_PID=$!
  $ wait_for_line_with_timeout .#dune-output ready 500
  $ query_ocaml_merlin_pp input.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ touch _build/release
  $ stop_dune_quiet
  $ query_ocaml_merlin_pp input.txt | grep -E 'ERROR|UNIT_NAME'
   (UNIT_NAME dune__exe__Foo)
