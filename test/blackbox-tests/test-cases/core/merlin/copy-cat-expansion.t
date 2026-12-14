A single cat argument may expand to one or several paths. Merlin loses
the fallback mapping even when exactly one path is selected.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > first.txt
  $ echo 'let value = 43' > second.txt
  $ echo 'let value = 44' > third.txt
  $ echo 'let extra = 1' > extra.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# first.txt foo)))
  > (rule (action (with-stdout-to foo.ml (cat %{dep:foo}))))
  > (rule (action (copy# second.txt bar)))
  > (rule (deps (:src bar)) (action (with-stdout-to bar.ml (cat %{src}))))
  > (rule (action (copy# third.txt baz)))
  > (rule (deps baz extra.txt) (action (with-stdout-to baz.ml (cat %{deps}))))
  > EOF
  $ dune build @check foo.ml bar.ml baz.ml
  $ cat _build/default/baz.ml
  # 1 "third.txt"
  let value = 44
  let extra = 1
  $ query_ocaml_merlin_pp first.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ query_ocaml_merlin_pp second.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file second.txt. Try calling 'dune build'."))
  $ query_ocaml_merlin_pp third.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file third.txt. Try calling 'dune build'."))
