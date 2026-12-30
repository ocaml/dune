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

  $ build_pkg usetest 2>&1 | censor
  abool: true
  astring: foobar
  somestrings: foo bar
  share path: $PWD/_build/.sandbox/$DIGEST1/_private/default/.packages/$DIGEST2/share/test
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
  -> required by _build/default/.pkg/test/_install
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

.config files with newer opam-version headers are accepted:

  $ make_lockpkg cfg21 <<'EOF'
  > (version 0.0.1)
  > (build
  >  (system "\| cat >cfg21.config <<EOF
  >          "\| opam-version: "2.1"
  >          "\| variables { x: "from21" }
  >          "\| EOF
  >  ))
  > EOF

  $ build_pkg cfg21

Versionless 2.0 .config files accept a variables {} section:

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
  > (depends cfg20nover)
  > (build
  >  (system "echo %{pkg:cfg20nover:x}"))
  > EOF

  $ build_pkg usecfgs 2>&1 | dune_cmd subst 'File .*:' 'File $REDACTED:'
  from20
