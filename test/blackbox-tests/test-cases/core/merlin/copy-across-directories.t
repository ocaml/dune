A library in a subdirectory copies an input from its parent. Merlin finds
the generated module but not the original input.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ mkdir lib
  $ echo 'let value = 42' > input.txt
  $ cat > lib/dune <<EOF
  > (library (name foo))
  > (rule (action (copy# ../input.txt foo.ml)))
  > EOF
  $ dune build lib/.merlin-conf/lib-foo lib/foo.ml
  $ lookup () { query_ocaml_merlin_pp "$1" | grep -E 'UNIT_NAME|ERROR'; }
  $ lookup lib/foo.ml
   (UNIT_NAME foo)
  $ lookup input.txt
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))

A source with its own configuration keeps it when copied to another
directory.

  $ echo '(library (name original))' > dune
  $ echo 'let value = 43' > original.ml
  $ echo '(rule (action (copy# ../original.ml bar.ml)))' >> lib/dune
  $ dune build .merlin-conf/lib-original lib/.merlin-conf/lib-foo lib/bar.ml
  $ lookup lib/bar.ml
   (UNIT_NAME foo__Bar)
  $ lookup original.ml
   (UNIT_NAME original)
