The implementation is copied from a path chosen after compiling the
interface. The interface itself only needs the Merlin configuration.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'val value : int' > foo.mli
  $ echo 'let value = 42' > input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# %{read:path} foo.ml)))
  > (rule (deps %{cmi:Foo}) (action (with-stdout-to path (echo input.txt))))
  > EOF
  $ dune build .merlin-conf/lib-foo
  $ test ! -e _build/default/path
  $ dune build @check foo.cma
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)

A path can also be known before its contents are available.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# %{dep:generated.txt} foo.ml)))
  > (rule (deps %{cmi:Foo}) (action (copy input.txt generated.txt)))
  > EOF
  $ dune build @check foo.cma
  $ query_ocaml_merlin_pp generated.txt | grep UNIT_NAME
   (UNIT_NAME foo)

An unrelated destination in the same action can depend on the interface.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (targets foo.ml extra.txt)
  >  (deps input.txt)
  >  (action
  >   (no-infer
  >    (progn
  >     (copy# input.txt foo.ml)
  >     (copy# input.txt %{read:dest})))))
  > (rule (deps %{cmi:Foo}) (action (with-stdout-to dest (echo extra.txt))))
  > EOF
  $ dune build @check foo.cma
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
