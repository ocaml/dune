A dependency rewritten with the same content after it was hashed, but before an
action using it starts, has not changed: the action's output must still be
stored in the shared cache.

See #16532.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/cache
  $ export GATE=$PWD/gate
  $ export LOG=$PWD/log

[z] depends on [x], so it only starts once [x] is built and hashed, and [y]
only starts once [z] is done. While [z] is blocked on the gate, [x] has been
hashed and [y] has not started yet. [y] logs every run, to tell a run from a
restoration from the cache.

  $ make_dune_project 3.0
  $ cat > dune <<'EOF'
  > (rule
  >  (targets z)
  >  (deps x)
  >  (action (with-stdout-to z (system "read _ < %{env:GATE=} || true"))))
  > (rule
  >  (targets y)
  >  (deps x z)
  >  (action (with-stdout-to y (system "echo ran >> %{env:LOG=}; cat x"))))
  > EOF
  $ echo hello > x
  $ mkfifo gate

Replace [x] with a new file with the same content while [z] is blocked on the
gate.

  $ dune build ./y & pid=$!
  > exec 3> gate
  > rm _build/default/x
  > echo hello > _build/default/x
  > exec 3>&-
  > wait $pid
  $ cat log
  ran

A fresh build restores the output from the cache instead of running the
action again. The gate becomes an empty file so [z] would not block.

  $ rm -rf _build gate
  $ touch gate
  $ dune build ./y
  $ cat _build/default/y
  hello
  $ cat log
  ran
