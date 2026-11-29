:standard in :include'd files is honored (issue #13225)

When :standard is used inside an :include'd file, environment flags are applied.

  $ make_dune_project 3.18

Set a custom flag in the environment:

  $ cat > dune <<EOF
  > (env
  >  (dev
  >   (flags (-w -8))))
  > (library
  >  (name direct)
  >  (modules direct)
  >  (flags (:standard)))
  > (library
  >  (name included)
  >  (modules included)
  >  (flags (:include flags.sexp)))
  > (rule
  >  (action (write-file flags.sexp "(:standard)")))
  > EOF

  $ cat > direct.ml <<EOF
  > let x = 1
  > EOF

  $ cat > included.ml <<EOF
  > let x = 1
  > EOF

  $ show_flags() {
  >   dune trace cat \
  >     | jq_dune -r --arg f "$1" 'processes | select(.args.process_args | last == $f) | .args.process_args | join(" ")'
  > }

Direct :standard correctly picks up the environment flag:

  $ dune build direct.cma
  $ show_flags direct.ml | grep -o '\-w -8'
  -w -8

:include containing :standard also picks up the environment flag:

  $ dune build included.cma
  $ show_flags included.ml | grep -o '\-w -8'
  -w -8

:include without :standard does not evaluate :standard from (env ...):

  $ mkdir lazy-env
  $ cat > lazy-env/dune <<EOF
  > (env
  >  (dev
  >   (flags (:include env-flags.sexp))))
  > (rule
  >  (target env-flags.sexp)
  >  (action (bash "echo 'env-flags evaluated' >&2; exit 1")))
  > (rule
  >  (action (write-file override.sexp "(-w -9)")))
  > (library
  >  (name override)
  >  (modules override)
  >  (flags (:include override.sexp)))
  > EOF
  $ cat > lazy-env/override.ml <<EOF
  > let x = 1
  > EOF

  $ dune build lazy-env/override.cma
  $ show_flags lazy-env/override.ml | grep -o '\-w -9'
  -w -9

:standard alongside an :include currently waits for the :include to expand
before evaluating :standard, so a failing :include prevents :standard from
being evaluated in parallel:

  $ mkdir parallel-env
  $ cat > parallel-env/dune <<EOF
  > (env
  >  (dev
  >   (flags (:include missing-env.sexp))))
  > (library
  >  (name both_missing)
  >  (modules both_missing)
  >  (flags (:standard (:include missing-lib.sexp))))
  > EOF
  $ cat > parallel-env/both_missing.ml <<EOF
  > let x = 1
  > EOF

  $ dune build parallel-env/both_missing.cma
  File "parallel-env/.merlin-conf/_unknown_", line 1, characters 0-0:
  Error: No rule found for parallel-env/missing-lib.sexp
  [1]
