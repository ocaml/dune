A dependency changing after it was hashed, but before an action using it
starts, must not let the action's output reach the shared cache under the
dependency's original digest.

See #16532.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/cache
  $ export GATE=$PWD/gate

[z] depends on [x], so it only starts once [x] is built and hashed, and [y]
only starts once [z] is done. While [z] is blocked on the gate, [x] has been
hashed and [y] has not started yet.

Since dune lang 3.25, rules are sandboxed and their processes cannot write
outside of their sandbox where Landlock is available. This does not prevent the
issue: the dependency is changed from outside dune.

  $ make_dune_project 3.25
  $ cat > dune <<'EOF'
  > (rule
  >  (targets z)
  >  (deps x)
  >  (action (with-stdout-to z (system "read _ < %{env:GATE=} || true"))))
  > (rule
  >  (targets y)
  >  (deps x z)
  >  (action (with-stdout-to y (system "cat x"))))
  > EOF
  $ echo hello > x
  $ mkfifo gate

Rewrite [x] while [z] is blocked on the gate.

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
