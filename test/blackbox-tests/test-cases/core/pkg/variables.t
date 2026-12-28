Test that we can set variables

  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (build
  >  (system "\| cat >test.config <<EOF
  >          "\| opam-version: "2.0"
  >          "\| variables {
  >          "\|   abool: true
  >          "\|   astring: "foobar"
  >          "\|   somestrings: ["foo" "bar"]
  >          "\|   version: "1.2.3"
  >          "\| }
  >          "\| EOF
  >  ))
  > EOF

  $ make_lockpkg usetest <<EOF
  > (version 0.0.1)
  > (depends test)
  > (build
  >  (progn
  >   (system "\| echo abool: %{pkg:test:abool}
  >           "\| echo astring: %{pkg:test:astring}
  >           "\| echo somestrings: %{pkg:test:somestrings}
  >           "\| echo share path: %{pkg:test:share}
  >           "\| echo version: %{pkg:test:version}
  >   )
  >   (run mkdir -p %{prefix})))
  > EOF

  $ build_pkg usetest
  abool: true
  astring: foobar
  somestrings: foo bar
  share path: $TESTCASE_ROOT/_build/_private/default/.pkg/test/target/share/test
  version: 1.2.3

  $ show_pkg_cookie test
  { files = []
  ; variables =
      [ ("abool", Bool true)
      ; ("astring", String "foobar")
      ; ("somestrings", Strings [ "foo"; "bar" ])
      ; ("version", String "1.2.3")
      ]
  }

Now we demonstrate we get a proper error from invalid .config files:

  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (build
  >  (system "\| cat >test.config <<EOF
  >          "\| this is dummy text
  >          "\| EOF
  >  ))
  > EOF

  $ build_pkg test 2>&1 | dune_cmd subst 'File .*:' 'File $REDACTED:'
  Error:
  File $REDACTED:
  1 | this is dummy text
           ^^
  Error parsing test.config
  Reason: Parse error
  -> required by _build/_private/default/.pkg/test/target
  [1]

A package may bind a variable twice in its .config file. Like opam, the first
binding should be used:

  $ make_lockpkg twice <<'EOF'
  > (version 0.0.1)
  > (build
  >  (system "\| cat >twice.config <<EOF
  >          "\| opam-version: "2.0"
  >          "\| variables {
  >          "\|   x: "first"
  >          "\|   x: "second"
  >          "\| }
  >          "\| EOF
  >  ))
  > EOF

  $ make_lockpkg usetwice <<'EOF'
  > (version 0.0.1)
  > (depends twice)
  > (build
  >  (system "echo x: %{pkg:twice:x}"))
  > EOF

  $ build_pkg usetwice 2>&1 | grep 'Map.of_list_exn\|x:'
  x: first

Bug: unsupported opam-version in .config escapes as an internal crash:

  $ make_lockpkg badver <<'EOF'
  > (version 0.0.1)
  > (build
  >  (system "\| cat >badver.config <<EOF
  >          "\| opam-version: "2.1"
  >          "\| variables { x: "1" }
  >          "\| EOF
  >  ))
  > EOF

  $ build_pkg badver 2>&1 | dune_cmd subst 'File .*:' 'File $REDACTED:' | dune_cmd subst '_build/\.sandbox/[^/]+/' '_build/.sandbox/$HASH/' | head -n 3
  Error: exception In
  _build/.sandbox/$HASH/_private/default/.pkg/badver/source/badver.config:
  unsupported or missing file format version; should be 2.0 or older
  [1]

Opam 1.2 .config files ignore the opam-version header, and versionless 2.0
.config files accept a variables {} section:

  $ make_lockpkg cfg12 <<'EOF'
  > (version 0.0.1)
  > (build
  >  (system "\| cat >cfg12.config <<EOF
  >          "\| opam-version: "1.2"
  >          "\| x: "from12"
  >          "\| EOF
  >  ))
  > EOF

  $ make_lockpkg cfg20nover <<'EOF'
  > (version 0.0.1)
  > (build
  >  (system "\| cat >cfg20nover.config <<EOF
  >          "\| variables { x: "from20" }
  >          "\| EOF
  >  ))
  > EOF

  $ make_lockpkg usecfgs <<'EOF'
  > (version 0.0.1)
  > (depends cfg12 cfg20nover)
  > (build
  >  (system "echo %{pkg:cfg12:x} %{pkg:cfg20nover:x}"))
  > EOF

  $ build_pkg usecfgs 2>&1 | dune_cmd subst 'File .*:' 'File $REDACTED:'
  Error:
  File $REDACTED:
  1 | variables { x: "from20" }
      ^^^^^^^^^^^^^^^^^^^^^^^^^
  Error parsing cfg20nover.config
  Reason: expected variable binding
  -> required by _build/_private/default/.pkg/cfg20nover/target/cookie
  -> required by Computing closure for package "usecfgs"
  -> required by _build/_private/default/.pkg/usecfgs/target
  [1]
