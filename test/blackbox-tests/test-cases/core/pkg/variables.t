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

Unsupported opam-version in .config is reported as a user error:

  $ make_lockpkg badver <<'EOF'
  > (version 0.0.1)
  > (build
  >  (system "\| cat >badver.config <<EOF
  >          "\| opam-version: "2.1"
  >          "\| variables { x: "1" }
  >          "\| EOF
  >  ))
  > EOF

  $ build_pkg badver 2>&1 | dune_cmd subst 'File .*:' 'File $REDACTED:'
  Error:
  File $REDACTED:
  Error parsing badver.config
  Reason: unsupported or missing file format version; should be 2.0 or older
  -> required by _build/_private/default/.pkg/badver/target
  [1]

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

An exported variable can use what the build of its package wrote to its .config
file. In opam-repository, ocaml-env-msvc64 uses this to export where it found
Visual Studio.

  $ make_lockpkg exports <<'EOF'
  > (version 0.0.1)
  > (build
  >  (system "\| cat >exports.config <<EOF
  >          "\| opam-version: "2.0"
  >          "\| variables { x: "from config" }
  >          "\| EOF
  >  ))
  > (exported_env (= EXPORTED_X %{pkg-self:x}))
  > EOF

  $ make_lockpkg useexports <<'EOF'
  > (version 0.0.1)
  > (depends exports)
  > (build
  >  (progn
  >   (system "echo variable: %{pkg:exports:x}")
  >   (system "echo exported: $EXPORTED_X")))
  > EOF

CR: The .config file isn't read, so the variable is reported as undefined. Both
lines should print "from config".

  $ build_pkg useexports
  File "dune.lock/exports.pkg", line 8, characters 28-41:
  8 | (exported_env (= EXPORTED_X %{pkg-self:x}))
                                  ^^^^^^^^^^^^^
  Error: Undefined package variable: x
  [1]
