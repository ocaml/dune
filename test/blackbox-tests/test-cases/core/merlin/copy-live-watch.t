The generated module is available during a watch build, but its original
source has no Merlin configuration until the Dune process exits.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ touch first.txt second.txt
  $ printf first.txt > origin
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# %{read:origin} foo.ml)))
  > EOF
  $ lookup () {
  >   query_ocaml_merlin_pp "$1" | grep -E 'ERROR|UNIT_NAME'
  > }
  $ start_dune
  $ build .merlin-conf/lib-foo foo.ml
  Success
  $ lookup foo.ml
   (UNIT_NAME foo)
  $ lookup first.txt
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ printf second.txt > origin
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build foo.ml
  Success
  $ lookup first.txt
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
  $ lookup second.txt
  ((ERROR "No config found for file second.txt. Try calling 'dune build'."))
  $ stop_dune_quiet
  $ lookup second.txt
   (UNIT_NAME foo)

In watch mode, a failed copy# must not be published by a later
successful request for the same destination.

  $ touch input.txt other.txt
  $ echo '(library (name foo)) (rule (action (copy# input.txt foo.ml)))' > dune
  $ dune build .merlin-conf/lib-foo foo.ml
  $ start_dune
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (targets foo.ml missing) (action (copy# other.txt foo.ml)))
  > EOF
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build foo.ml
  Failure
  [1]
  $ lookup input.txt
   (UNIT_NAME foo)
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (write-file foo.ml "")))
  > EOF
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build foo.ml
  Success
  $ lookup other.txt
  ((ERROR "No config found for file other.txt. Try calling 'dune build'."))
  $ stop_dune_quiet

Concurrent goals can share a copy. The first client to finish must see
the mapping even if the other client is still building its other target.

  $ mv input.txt _original
  $ export DUNE_CONFIG__LANDLOCK=disabled
  $ sync_dir=$(mktemp -d)
  $ slow_started=$sync_dir/started release=$sync_dir/release gate=$sync_dir/gate
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (target ready) (action (bash "touch '$gate'; touch ready")))
  > (rule (target input.txt)
  >  (action (bash "while ! test -f '$gate'; do sleep 0.02; done; touch input.txt")))
  > (rule (action (copy# input.txt foo.ml)))
  > (rule (target slow)
  >  (action (bash "touch '$slow_started'; while ! test -f '$release'; do sleep 0.02; done; touch slow")))
  > EOF
  $ start_dune -j 4
  $ build .merlin-conf/lib-foo
  Success
  $ dune rpc build --wait foo.ml slow > slow.out 2>&1 &
  $ slow=$!
  $ with_timeout dune_cmd wait-for-file-to-appear "$slow_started"
  $ build foo.ml ready
  Success
  $ lookup input.txt
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ touch "$release"
  $ wait_for_pid_to_exit_with_timeout "$slow" 200 || cat slow.out
  $ wait "$slow"
  $ cat slow.out
  Success
  $ lookup input.txt
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ stop_dune_quiet
