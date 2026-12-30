The action copies a file but does not produce all its declared targets.
Dune removes the partial output. Merlin should ignore the stale mapping.

  $ make_dune_project 3.25
  $ touch input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (targets foo.ml missing) (action (copy# input.txt foo.ml)))
  > EOF
  $ dune build .merlin-conf/lib-foo
  $ query_ocaml_merlin_pp foo.ml | grep UNIT_NAME
   (UNIT_NAME foo)
  $ dune build foo.ml 2>&1 | grep 'failed to generate'
  Error: Rule failed to generate the following targets:
  [1]
  $ test ! -e _build/default/foo.ml
  $ query_ocaml_merlin_pp input.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))

A successful copy remains available when a later rule fails. Use a new
source and make the failing rule depend on the successful one.

  $ export DUNE_CACHE=disabled
  $ touch other.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# other.txt foo.ml)))
  > (rule (targets broken missing) (deps foo.ml)
  >  (action (copy# input.txt broken)))
  > EOF
  $ dune build broken 2>&1 | grep 'failed to generate'
  Error: Rule failed to generate the following targets:
  [1]
  $ query_ocaml_merlin_pp other.txt | grep -E 'ERROR|UNIT_NAME'
   (UNIT_NAME foo)

In watch mode the successful copy is not visible until the server exits.

  $ mv _build _before_watch
  $ start_dune
  $ build .merlin-conf/lib-foo broken
  Failure
  [1]
  $ query_ocaml_merlin_pp other.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file other.txt. Try calling 'dune build'."))
  $ stop_dune_quiet
  $ query_ocaml_merlin_pp other.txt | grep -E 'ERROR|UNIT_NAME'
   (UNIT_NAME foo)

A rule rejected before cache lookup leaves the previous mapping intact.
The optional diff consumes a source file, which is rejected only for
unsandboxed rules. User rules require sandboxing from Dune language 3.23.

  $ make_dune_project 3.22
  $ export DUNE_SANDBOX=none
  $ touch corrected
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (target foo.ml)
  >  (action (progn (copy# input.txt foo.ml) (diff? other.txt corrected))))
  > EOF
  $ dune build foo.ml 2>&1 | grep 'Optional diff'
  Error: Optional diff action cannot consume corrected in an unsandboxed rule
  [1]
  $ query_ocaml_merlin_pp other.txt | grep -E 'ERROR|UNIT_NAME'
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp input.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
