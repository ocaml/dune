Verify that watch-mode failure summaries count only error-severity diagnostics
and exclude non-fatal warning/alert diagnostics from the same failed build.

  $ make_dune_project 3.11
  $ cat > dune <<'EOF'
  > (executable (name foo))
  > EOF
  $ cat > foo.ml <<'EOF'
  > module A : sig
  >   val f : unit
  >   [@@alert foo "foobar"]
  > end = struct
  >   let f = ()
  > end
  > 
  > let f = A.f
  > let g = A.f
  > EOF

  $ start_dune
  $ build ./foo.exe
  Failure
  [1]
  $ wait_for_watch_build_summary 1
  $ stop_dune | grep 'waiting for filesystem changes'
  Had 2 errors, waiting for filesystem changes...
