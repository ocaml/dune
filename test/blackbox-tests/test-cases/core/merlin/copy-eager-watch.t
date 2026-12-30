An eager watch build picks up a new copy# source. Even after the rebuild
has finished, Merlin cannot find its configuration until Dune exits.

  $ make_dune_project 3.25
  $ touch first.txt second.txt
  $ printf first.txt > origin
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# %{read:origin} foo.ml)))
  > EOF
  $ dune build --watch --cache=disabled .merlin-conf/lib-foo foo.ml > .#dune-output 2>&1 &
  $ DUNE_PID=$!
  $ wait_for_watch_build_summary 1
  $ head -n 1 _build/default/foo.ml
  # 1 "first.txt"
  $ lookup () { query_ocaml_merlin_pp "$1" | grep -E 'UNIT_NAME|ERROR'; }
  $ lookup first.txt
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))

  $ printf second.txt > origin
  $ wait_for_watch_build_summary 2
  $ head -n 1 _build/default/foo.ml
  # 1 "second.txt"
  $ query_ocaml_merlin_pp foo.ml | grep UNIT_NAME
   (UNIT_NAME foo)
  $ lookup first.txt
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ lookup second.txt
  ((ERROR "No config found for file second.txt. Try calling 'dune build'."))
  $ stop_dune_quiet
  $ lookup second.txt
   (UNIT_NAME foo)
