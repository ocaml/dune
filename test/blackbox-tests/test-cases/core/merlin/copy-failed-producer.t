The action copies a file but does not produce all its declared targets.
Do not publish the mapping.

  $ make_dune_project 3.16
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
  $ query_ocaml_merlin_pp input.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))

A successful copy remains available even if a different rule fails.

  $ touch other.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# input.txt foo.ml)))
  > (rule (targets broken missing) (action (copy# other.txt broken)))
  > EOF
  $ dune build foo.ml broken 2>&1 | grep 'failed to generate'
  Error: Rule failed to generate the following targets:
  [1]
  $ query_ocaml_merlin_pp input.txt | grep -E 'ERROR|UNIT_NAME'
   (UNIT_NAME foo)

Rejecting a rule before the cache lookup must not attribute an older
target to the new action. Here the optional diff consumes a source file.

  $ export DUNE_SANDBOX=none
  $ touch corrected
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (target foo.ml)
  >  (action (progn (copy# other.txt foo.ml) (diff? input.txt corrected))))
  > EOF
  $ dune build foo.ml 2>&1 | grep 'Optional diff'
  Error: Optional diff action cannot consume corrected in an unsandboxed rule
  [1]
  $ query_ocaml_merlin_pp input.txt | grep -E 'ERROR|UNIT_NAME'
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp other.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file other.txt. Try calling 'dune build'."))
