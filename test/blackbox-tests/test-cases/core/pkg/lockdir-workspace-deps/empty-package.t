A lock-dir package depends on an empty workspace package (one declared
with [(allow_empty)] and no source content).

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws-empty) (allow_empty))
  > EOF

The lock dir contains one package "consumer" that declares "ws-empty"
as a dependency:

  $ make_lockdir
  $ make_lockpkg consumer <<EOF
  > (version 0.0.1)
  > (depends ws-empty)
  > (build (run echo "building consumer"))
  > EOF

A rule depends on the lock-dir package:

  $ write_lockdir_consumer_rule

Lock-dir validation recognises empty workspace packages as valid dependency
targets:

  $ dune build out 2>&1
  building consumer
