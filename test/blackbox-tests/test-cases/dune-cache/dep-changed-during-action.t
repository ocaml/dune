A dependency changing while an action runs must not let the action's output
reach the shared cache under the dependency's original digest.

See #16532.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/cache
  $ export GATE=$PWD/gate

Since dune lang 3.25, rules are sandboxed and their processes cannot write
outside of their sandbox where Landlock is available. This does not prevent the
issue: the dependency is changed from outside dune.

  $ make_dune_project 3.25
  $ cat > dune <<'EOF'
  > (rule
  >  (targets y)
  >  (deps x)
  >  (action
  >   (with-stdout-to y
  >    (system "read _ < %{env:GATE=}; cat x 2>/dev/null || true"))))
  > EOF
  $ echo hello > x
  $ mkfifo gate

Rewrite the dependency while the action is blocked on the gate.

  $ dune build ./y & pid=$!
  > exec 3> gate
  > rm _build/default/x
  > echo bye > _build/default/x
  > exec 3>&-
  > wait $pid

A fresh build must not restore the output computed from the rewritten
dependency. The gate becomes an empty file so the action does not block.

Currently, it does:

  $ rm -rf _build gate
  $ touch gate
  $ dune build ./y
  $ cat _build/default/y
  hello
