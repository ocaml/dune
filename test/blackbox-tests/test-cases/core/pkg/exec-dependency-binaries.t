Binaries installed by lock-dir dependencies can be run with `dune exec`.

  $ make_lockdir
  $ make_lockpkg foo <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (system "\| cat > mybin <<'EOI'
  >           "\| #!/usr/bin/env bash
  >           "\| echo from foo "$@"
  >           "\| EOI
  >   )
  >   (system "chmod +x mybin")
  >   (system "echo 'bin: [ \"mybin\" ]' > foo.install")))
  > EOF
  $ make_dune_project 3.26

  $ command -v mybin || echo "mybin not on PATH"
  mybin not on PATH

Without a package scope, dune exec looks for its argument in the opaque
packages, building them:

  $ dune exec mybin
  from foo

Declaring the dependency in a directory scope keeps it available:

  $ echo '(package (name consumer) (allow_empty) (dir .) (depends foo))' >> dune-project
  $ dune exec mybin
  from foo

  $ dune exec -- mybin arg1 arg2
  from foo arg1 arg2

  $ mkdir sub
  $ cd sub && dune exec --root .. mybin
  from foo
  $ cd ..

An undeclared native package should neither shadow foo's binary nor need a
readable source for this lookup:

  $ mkdir _other
  $ (cd _other && make_dune_project_with_package 3.25 other)
  $ echo '(install (section bin) (files mybin))' > _other/dune
  $ printf '#!/bin/sh\necho from other\n' > _other/mybin
  $ chmod +x _other/mybin
  $ make_dune_source_lockpkg native other "$PWD/_other"
  $ dune exec mybin
  from other
  $ rm -r _other
  $ dune exec mybin 2>err
  [1]
  $ grep -o 'does not exist' err
  does not exist
