Each install cookie should be deserialised at most once per build.

  $ make_lockdir

  $ make_lockpkg base <<EOF
  > (version 0.0.1)
  > (build
  >  (system "touch base.install"))
  > EOF

Two rules, both depending on package base:

  $ make_dune_project 3.26

  $ cat >dune <<EOF
  > (alias (name all) (deps (alias use1) (alias use2)))
  > (rule (alias use1) (deps (package base)) (action (write-file out1 ok)))
  > (rule (alias use2) (deps (package base)) (action (write-file out2 ok)))
  > EOF

  $ DUNE_TRACE="persistent" dune build out1 out2

Count install-cookie loads in this build. Neither rule needs to load the cookie:

  $ dune trace cat | jq -s '
  >   [ .[] | select(.args.module == "INSTALL-COOKIE" and .args.operation == "load") ]
  >   | length
  > '
  0

Two locked packages, both depending on package base:

  $ make_lockpkg a <<EOF
  > (version 0.0.1)
  > (depends base)
  > (build
  >  (run true))
  > EOF

  $ make_lockpkg b <<EOF
  > (version 0.0.1)
  > (depends base)
  > (build
  >  (run true))
  > EOF

  $ cat >dune <<EOF
  > (rule
  >  (deps
  >   (package a)
  >   (package b))
  >  (action
  >   (write-file out ok)))
  > EOF

  $ DUNE_TRACE="persistent" dune build out

Count install-cookie loads in this build. Each of a and b currently loads the
cookie of base separately:

  $ dune trace cat | jq -s '
  >   [ .[] | select(.args.module == "INSTALL-COOKIE" and .args.operation == "load") ]
  >   | length
  > '
  2
