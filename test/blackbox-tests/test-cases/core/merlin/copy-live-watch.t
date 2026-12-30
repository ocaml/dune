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

A failed replacement invalidates the old mapping. After a subsequent
successful write to the same target, the failed copy's mapping should
not resolve, even after the server exits.

  $ touch failed.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (targets foo.ml missing) (action (copy# failed.txt foo.ml)))
  > EOF
  $ start_dune
  $ build foo.ml
  Failure
  [1]
  $ lookup second.txt
  ((ERROR "No config found for file second.txt. Try calling 'dune build'."))
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (write-file foo.ml "")))
  > EOF
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build foo.ml
  Success
  $ lookup failed.txt
  ((ERROR "No config found for file failed.txt. Try calling 'dune build'."))
  $ stop_dune_quiet
  $ lookup failed.txt
  ((ERROR "No config found for file failed.txt. Try calling 'dune build'."))

Two concurrent requests share a copy. The second request unblocks the
input while the first is still waiting for slow. Neither client can see
the mapping before the server exits.

  $ export DUNE_CONFIG__LANDLOCK=disabled
  $ sync_dir=$(mktemp -d)
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (target ready) (action (run touch "$sync_dir/go" ready)))
  > (rule (target input.txt)
  >  (action
  >   (progn
  >    (run dune_cmd wait-for-file-to-appear "$sync_dir/go")
  >    (write-file input.txt ""))))
  > (rule (action (copy# input.txt foo.ml)))
  > (rule (target slow)
  >  (action
  >   (progn
  >    (run touch "$sync_dir/started")
  >    (run dune_cmd wait-for-file-to-appear "$sync_dir/release")
  >    (write-file slow ""))))
  > EOF
  $ start_dune -j 4
  $ build .merlin-conf/lib-foo
  Success
  $ build foo.ml slow > "$sync_dir/first" 2>&1 &
  $ first=$!
  $ with_timeout dune_cmd wait-for-file-to-appear "$sync_dir/started"
  $ build foo.ml ready
  Success
  $ test ! -s "$sync_dir/first"
  $ lookup input.txt
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ touch "$sync_dir/release"
  $ wait "$first"
  $ cat "$sync_dir/first"
  Success
  $ lookup input.txt
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ stop_dune_quiet
  $ lookup input.txt
   (UNIT_NAME foo)
