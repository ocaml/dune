Rule plugin definitions are checked per project, even when no plugin is
invoked.

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (using plugin 0.1)
  > EOF
  $ mkdir a b nested
  $ cat > nested/dune-project <<'EOF'
  > (lang dune 3.26)
  > (using plugin 0.1)
  > EOF
  $ cat > nested/dune <<'EOF'
  > (plugin
  >  (name nested_only)
  >  (executable ./rules.exe))
  > EOF

A definition in a parent directory comes before those of its sub-directories.

  $ cat > dune <<'EOF'
  > (plugin
  >  (name twice)
  >  (executable ./rules.exe))
  > EOF
  $ cp dune a/dune
  $ dune build
  File "a/dune", lines 1-3, characters 0-48:
  1 | (plugin
  2 |  (name twice)
  3 |  (executable ./rules.exe))
  Error: Rule plugin "twice" is defined more than once.
  The previous definition is at dune:1.
  [1]

Sibling directories are visited in order.

  $ rm dune
  $ cp a/dune b/dune
  $ dune build
  File "b/dune", lines 1-3, characters 0-48:
  1 | (plugin
  2 |  (name twice)
  3 |  (executable ./rules.exe))
  Error: Rule plugin "twice" is defined more than once.
  The previous definition is at a/dune:1.
  [1]

Check definition order when one, then both, files are context-dependent.

  $ echo '(enabled_if true)' >> a/dune
  $ dune build 2>&1 | grep 'previous definition'
  The previous definition is at b/dune:1.
  [1]
  $ cp a/dune b/dune
  $ dune build 2>&1 | grep 'previous definition'
  The previous definition is at b/dune:1.
  [1]

Plugins are looked up in the project of the invocation: a plugin of a nested
project is not found from its parent project, and the two projects may define
the same name.

  $ rm b/dune
  $ cat > nested/dune <<'EOF'
  > (plugin
  >  (name twice)
  >  (executable ./rules.exe))
  > (plugin
  >  (name nested_only)
  >  (executable ./rules.exe))
  > EOF
  $ cat > b/dune <<'EOF'
  > (plugin.nested_only)
  > EOF
  $ dune build
  File "b/dune", line 1, characters 0-20:
  1 | (plugin.nested_only)
      ^^^^^^^^^^^^^^^^^^^^
  Error: Rule plugin "nested_only" is not defined in this project.
  [1]
