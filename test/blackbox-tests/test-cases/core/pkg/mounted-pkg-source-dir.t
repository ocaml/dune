A workspace may contain a directory with the name used for mounted packages.
Its contents are not sources of the build.

  $ make_foo_consumer_with_source _source mounted
  $ make_dune_source_lockpkg native foo "$PWD/_source"

A workspace source-only glob should not see the mount. Without only_sources,
copy_files can read the same file from the build directory.

  $ mkdir out
  $ echo '(copy_files (only_sources) (files ../.pkg/foo/*.ml))' > out/dune
  $ dune build out/foo.ml
  File "out/dune", line 1, characters 34-50:
  1 | (copy_files (only_sources) (files ../.pkg/foo/*.ml))
                                        ^^^^^^^^^^^^^^^^
  Error: Does not match any files
  [1]

  $ echo '(copy_files ../.pkg/foo/*.ml)' > out/dune
  $ dune build out/foo.ml
  $ cat _build/default/out/foo.ml
  let message = "mounted"

Files in the workspace directory, including ones that shadow the package's
files and a dune file with a failing rule.

  $ mkdir -p .pkg/foo .pkg/other
  $ echo 'let message = "workspace"' > .pkg/foo/foo.ml
  $ echo stray > .pkg/foo/stray
  $ echo '(rule (alias default) (action (run false)))' > .pkg/other/dune
  $ echo '(rule (alias default) (action (run false)))' > .pkg/dune

  $ dune build main.exe
  $ _build/default/main.exe
  mounted
  $ dune build
  $ test ! -e _build/default/.pkg/foo/stray
  $ test ! -e _build/default/.pkg/other
  $ dune build _build/default/.pkg/foo/stray
  Error: Don't know how to build _build/default/.pkg/foo/stray
  [1]
  $ dune build @_build/default/.pkg/other/default
  Error: Don't know about directory .pkg/other specified on the command line!
  [1]

A typo in a mounted target should not point at the workspace's dirs stanza.

  $ cp dune dune.orig
  $ echo '(dirs :standard)' >> dune
  $ dune build _build/default/.pkg/foo/fooo.ml
  Error: Don't know how to build _build/default/.pkg/foo/fooo.ml
  Hint: directory .pkg exists on disk but is excluded by a (dirs ...) stanza at
  dune:2
  [1]
  $ mv dune.orig dune

Looking for suggestions should not load unrelated workspace rules.

  $ echo '(dynamic_include missing)' > out/dune
  $ dune build _build/default/.pkg/foo/stray
  Error: Dependency cycle between:
     dynamic_include out/missing in directory out
  [1]

Explicitly including the directory in the workspace is an error.

  $ echo '(dirs :standard .pkg)' >> dune
  $ dune build main.exe
  File ".pkg", line 1, characters 0-0:
  Error: The directory .pkg is reserved for locked packages and cannot be part
  of the workspace.
  [1]
