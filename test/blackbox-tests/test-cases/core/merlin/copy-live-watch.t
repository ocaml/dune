The generated module is available during a watch build, but its original
source has no Merlin configuration until the Dune process exits.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ touch first.txt second.txt
  $ printf first.txt > origin
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# %{read:origin} foo.ml)))
  > EOF
  $ lookup () {
  >   query_ocaml_merlin_pp "$1" | grep -E 'ERROR|UNIT_NAME'
  > }
  $ start_dune
  $ build .merlin-conf/lib-foo foo.ml
  Success
  $ lookup foo.ml
   (UNIT_NAME foo)
  $ lookup first.txt
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ printf second.txt > origin
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build foo.ml
  Success
  $ lookup first.txt
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ lookup second.txt
  ((ERROR "No config found for file second.txt. Try calling 'dune build'."))
  $ stop_dune_quiet
  $ lookup second.txt
   (UNIT_NAME foo)
