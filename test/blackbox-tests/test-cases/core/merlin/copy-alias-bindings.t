A copy# to a filename without its extension followed by an ordinary
copy to the module works with dependency expressions too.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ echo 'let value = 43' > named.txt
  $ echo 'let value = 44' > all.txt
  $ echo 'let value = 45' > env.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# %{dep:input.txt} foo)))
  > (rule (action (copy foo foo.ml)))
  > (rule (deps (:src named.txt)) (action (copy# %{src} named)))
  > (rule (action (copy named named.ml)))
  > (rule (deps all.txt) (action (copy# %{deps} all)))
  > (rule (action (copy all all.ml)))
  > (rule (action (copy# %{env:DUNE_COPY_SOURCE=env.txt} env)))
  > (rule (action (copy env env.ml)))
  > EOF
  $ dune build @check
  $ for src in input named all env; do
  >   query_ocaml_merlin_pp "$src.txt" | grep UNIT_NAME
  > done
   (UNIT_NAME foo)
   (UNIT_NAME foo__Named)
   (UNIT_NAME foo__All)
   (UNIT_NAME foo__Env)
