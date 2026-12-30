A Melange source is also copied to another module in the default mode.
A single configuration should prefer the source, even after building the copy.

  $ make_melange_project 3.25 1.0
  $ export DUNE_CACHE=disabled
  $ touch platform.ml platform.melange.ml copied.melange.ml
  $ cat > dune <<EOF
  > (library (name app) (modes :standard melange))
  > (rule (action (copy# platform.melange.ml copied.ml)))
  > EOF
  $ dune build .merlin-conf/lib-app
  $ query_ocaml_merlin_pp platform.melange.ml | grep UNIT_NAME
   (UNIT_NAME app__Platform)
  $ dune build copied.ml
  $ query_ocaml_merlin_pp platform.melange.ml | grep UNIT_NAME
   (UNIT_NAME app__Platform)

Requesting all configurations returns both modes.

  $ merlin_configurations --json _build/default/.merlin-conf/lib-app \
  >   platform.melange.ml | jq -r '
  >   [.mode, (.directives[] | select(.[0] == "UNIT_NAME") | .[1])] | join(" ")'
  ocaml app__Copied
  melange app__Platform
