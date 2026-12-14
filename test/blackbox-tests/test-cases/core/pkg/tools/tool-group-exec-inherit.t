Running a tool from an inheriting group with "dune exec".

foo and qux both install a program called hello:

  $ mkrepo
  $ mkpkg bar <<EOF
  > EOF
  $ mkpkg foo <<'EOF'
  > depends: [ "bar" ]
  > install: [
  >   [ "mkdir" "-p" "%{bin}%" ]
  >   [ "sh" "-c" "printf '#!/bin/sh\necho hello from foo $@\n' > %{bin}%/hello" ]
  >   [ "chmod" "+x" "%{bin}%/hello" ]
  > ]
  > EOF
  $ mkpkg qux <<'EOF'
  > install: [
  >   [ "mkdir" "-p" "%{bin}%" ]
  >   [ "sh" "-c" "printf '#!/bin/sh\necho hello from qux\n' > %{bin}%/hello" ]
  >   [ "chmod" "+x" "%{bin}%/hello" ]
  > ]
  > EOF

  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends bar))
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > (tool_group
  >  (tools foo)
  >  (inherit (context default)))
  > (tool_group
  >  (tools qux)
  >  (inherit (context default)))
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.1


Nothing is locked yet, so hello is not found:

  $ dune exec hello
  Error: Program 'hello' not found!
  [1]

Once foo is locked, "dune exec" builds it and runs its hello. The group qux is
still not locked and is left alone:

  $ dune tools lock foo
  Solution for _build/.dev-tools.locks/foo
  
  Dependencies common to all supported platforms:
  - foo.0.0.1


  $ dune exec hello
  hello from foo

Arguments are passed on:

  $ dune exec hello -- a b
  hello from foo a b

With qux locked as well, two groups offer hello and dune refuses to pick one:

  $ dune tools lock qux
  Solution for _build/.dev-tools.locks/qux
  
  Dependencies common to all supported platforms:
  - qux.0.0.1


  $ dune exec hello
  Error: Program "hello" is provided by several tool groups: foo, qux.
  [1]

The project moves to a newer bar, which leaves the groups' lock directories
out of date:

  $ mkpkg bar 0.0.2 <<EOF
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.2


"dune exec" skips them with a warning, so hello is no longer found:

  $ dune exec hello
  File "dune-workspace", lines 9-11, characters 0-54:
   9 | (tool_group
  10 |  (tools foo)
  11 |  (inherit (context default)))
  Warning: Skipping tool group "foo": its lock directory is out of date, the
  packages of context "default" have changed since it was locked.
  Hint: Run 'dune tools lock foo'
  File "dune-workspace", lines 12-14, characters 0-54:
  12 | (tool_group
  13 |  (tools qux)
  14 |  (inherit (context default)))
  Warning: Skipping tool group "qux": its lock directory is out of date, the
  packages of context "default" have changed since it was locked.
  Hint: Run 'dune tools lock qux'
  Error: Program 'hello' not found!
  [1]

A program that has nothing to do with the groups still runs:

  $ dune exec echo -- from PATH
  File "dune-workspace", lines 9-11, characters 0-54:
   9 | (tool_group
  10 |  (tools foo)
  11 |  (inherit (context default)))
  Warning: Skipping tool group "foo": its lock directory is out of date, the
  packages of context "default" have changed since it was locked.
  Hint: Run 'dune tools lock foo'
  File "dune-workspace", lines 12-14, characters 0-54:
  12 | (tool_group
  13 |  (tools qux)
  14 |  (inherit (context default)))
  Warning: Skipping tool group "qux": its lock directory is out of date, the
  packages of context "default" have changed since it was locked.
  Hint: Run 'dune tools lock qux'
  from PATH
