Demonstrate that pending diff promotions are lost in watch mode when a
subsequent build fails due to a memoized failure.

  $ echo '(lang dune 3.20)' > dune-project
  $ echo "  $ echo hello" > a.t
  $ cat > b.t <<'EOF'
  >   $ echo world
  >   world
  > EOF

  $ start_dune
  $ dune rpc ping --wait
  Server appears to be responding normally

First build fails on a.t and registers a promotion for it.

  $ build "(alias runtest)"
  Failure
  [1]
  $ wait_for_watch_build_summary 1

  $ dune promotion list
  a.t

Now edit b.t (still passing) and trigger a rebuild of @runtest. a.t's failure
is served from Memo without re-running the cram test.

  $ cat > b.t <<'EOF'
  >   $ echo world2
  >   world2
  > EOF
  $ build "(alias runtest)"
  Failure
  [1]
  $ wait_for_watch_build_summary 2

The build still failed on a.t, so a.t should still be pending promotion.

  $ dune promotion list
  a.t
  $ dune promote a.t
  Success
  $ cat a.t
    $ echo hello
    hello

  $ build "(alias runtest)"
  Success

  $ stop_dune_quiet
