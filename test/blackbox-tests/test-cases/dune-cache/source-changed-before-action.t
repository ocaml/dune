A source file changing after it was hashed, but before an action reading it
starts, must not leave a record that makes a later build trust the action's
output once the source has its original content again.

Rules read source files through their copies in the build directory, and the
rule copying them cannot be held up at the right moment. A file outside the
workspace is read directly by the rule depending on it, and dune treats it like
a source file, so it stands in for one here.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_ROOT=$PWD/cache
  $ export GATE=$PWD/gate
  $ export SRC=$PWD/src

[z] depends on [src], so it only starts once [src] is hashed, and [y] only
starts once [z] is done. While [z] is blocked on the gate, [src] has been
hashed and [y] has not started yet.

  $ mkdir ws
  $ cat > ws/dune-project <<'EOF'
  > (lang dune 3.0)
  > EOF
  $ cat > ws/dune <<'EOF'
  > (rule
  >  (targets z)
  >  (deps %{env:SRC=})
  >  (action (with-stdout-to z (system "read _ < %{env:GATE=} || true"))))
  > (rule
  >  (targets y)
  >  (deps %{env:SRC=} z)
  >  (action (with-stdout-to y (system "cat %{env:SRC=}"))))
  > EOF
  $ echo A > src
  $ mkfifo gate

Save [src] with new content while [z] is blocked on the gate.

  $ dune build --root ws ./y & pid=$!
  > exec 3> gate
  > echo B > src
  > exec 3>&-
  > wait $pid
  $ cat ws/_build/default/y
  B

Put the original content back. The next build must rebuild [y] from it.

Currently, it does not: [y] was recorded as built from the original content of
[src], so it is considered up to date and keeps the new content.

  $ echo A > src
  $ rm gate
  $ touch gate
  $ dune build --root ws ./y
  $ cat ws/_build/default/y
  B
