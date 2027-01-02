A dependency cycle in one RPC build must not poison an unrelated target built
in a subsequent RPC build when no files changed in between.

  $ mkdir cycle && cd cycle
  $ make_dune_project 3.22
  $ cat > dune <<'EOF'
  > (rule
  >  (target a)
  >  (deps b)
  >  (action (copy b a)))
  > (rule
  >  (target b)
  >  (deps a)
  >  (action (copy a b)))
  > (rule
  >  (target shared)
  >  (action (bash "echo ok > shared")))
  > (rule
  >  (target left)
  >  (deps shared)
  >  (action (copy shared left)))
  > (rule
  >  (target right)
  >  (deps shared)
  >  (action (copy shared right)))
  > (rule
  >  (target good)
  >  (deps left right)
  >  (action (bash "cat left right > good")))
  > EOF
  $ start_dune
  $ with_timeout dune build ./a
  Error: Dependency cycle between:
     _build/default/a
  -> _build/default/b
  -> _build/default/a
  Error: Build failed with 1 error.
  [1]
  $ wait_for_watch_build_summary 1
  $ with_timeout dune build ./good
  Error: Dependency cycle between:
     _build/default/a
  -> _build/default/b
  -> _build/default/a
  -> required by _build/default/right
  -> required by _build/default/good
  Error: Build failed with 1 error.
  [1]
  $ cat _build/default/good
  cat: _build/default/good: No such file or directory
  [1]
  $ stop_dune_quiet
  $ cd ..

A target cancelled by --stop-on-first-error in one RPC build must not remain
cached as Build_cancelled and fail silently on a subsequent RPC build when no
files changed in between.

  $ mkdir stop-on-first-error && cd stop-on-first-error
  $ make_dune_project 3.22
  $ export MARKERS="$(mktemp -d)"
  $ cat > dune <<'EOF'
  > (rule
  >  (target good)
  >  (deps (sandbox none))
  >  (action
  >   (bash "if [ ! -f \"$MARKERS/started\" ]; then
  >            touch \"$MARKERS/started\";
  >            sleep 60;
  >          fi;
  >          echo ok > good")))
  > (rule
  >  (target bad)
  >  (deps (sandbox none))
  >  (action
  >   (bash "while [ ! -f \"$MARKERS/started\" ]; do sleep 0.05; done;
  >          echo boom >&2;
  >          exit 1")))
  > EOF
  $ start_dune -j 2 --stop-on-first-error
  $ with_timeout dune build ./good ./bad
  File "dune", lines 10-16, characters 0-162:
  10 | (rule
  11 |  (target bad)
  12 |  (deps (sandbox none))
  13 |  (action
  14 |   (bash "while [ ! -f \"$MARKERS/started\" ]; do sleep 0.05; done;
  15 |          echo boom >&2;
  16 |          exit 1")))
  boom
  Error: Build failed with 1 error.
  [1]
  $ wait_for_watch_build_summary 1
  $ with_timeout dune build ./good
  [1]
  $ cat _build/default/good
  cat: _build/default/good: No such file or directory
  [1]
  $ stop_dune_quiet
  $ cd ..
