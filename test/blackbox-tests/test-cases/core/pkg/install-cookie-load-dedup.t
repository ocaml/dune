Each install cookie should be deserialised at most once per build.

  $ make_lockdir

  $ loaded_cookies() {
  >   dune trace cat | jq -r '
  >     select(.args.module == "INSTALL-COOKIE" and .args.operation == "load")
  >     | .args.path
  >   '
  > }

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

The install cookies loaded in this build. Neither rule needs to load the cookie:

  $ loaded_cookies

A locked package depending on data, and a rule using a file of data:

  $ make_lockpkg data <<EOF
  > (version 0.0.1)
  > (install
  >  (system "echo contents > %{pkg-self:share}/file.txt"))
  > EOF

  $ make_lockpkg dependent <<EOF
  > (version 0.0.1)
  > (depends data)
  > (build
  >  (run true))
  > EOF

  $ cat >dune <<EOF
  > (rule
  >  (deps
  >   (package dependent))
  >  (action
  >   (with-stdout-to out
  >    (cat %{pkg:data:share:file.txt}))))
  > EOF

  $ DUNE_TRACE="persistent" dune build out

The install cookies loaded in this build. The dependent and %{pkg:...} currently
load the cookie of data separately:

  $ loaded_cookies
  _build/_private/default/.pkg/data/target/cookie
  _build/_private/default/.pkg/data/target/cookie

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

The install cookies loaded in this build. Each of a and b currently loads the
cookie of base separately:

  $ loaded_cookies
  _build/_private/default/.pkg/base/target/cookie
  _build/_private/default/.pkg/base/target/cookie
