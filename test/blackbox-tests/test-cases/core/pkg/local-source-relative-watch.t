Relative local package URLs keep tracking workspace filesystem events after
their backing has been represented as an absolute external package location.

  $ make_foo_consumer
  $ mkdir _source
  $ (cd _source && make_dune_project_with_package 3.25 foo)
  $ echo '(library (public_name foo))' > _source/dune
  $ echo 'let message = "original"' > _source/foo.ml
  $ make_lockpkg foo <<'EOF'
  > (version 1.0)
  > (source (fetch (url "file://_source")))
  > (build (run false))
  > EOF
  $ start_dune
  $ build main.exe
  Success
  $ _build/default/main.exe
  original

Edits, additions and deletions are visible in the same watch server.

  $ echo 'let message = "edited"' > _source/foo.ml
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build main.exe
  Success
  $ _build/default/main.exe
  edited
  $ echo 'let message = "added"' > _source/extra.ml
  $ echo 'let message = Extra.message' > _source/foo.ml
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build main.exe
  Success
  $ _build/default/main.exe
  added
  $ rm _source/extra.ml
  $ echo 'let message = "after deletion"' > _source/foo.ml
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build main.exe
  Success
  $ _build/default/main.exe
  after deletion
  $ test ! -e _build/default/.pkg/foo/extra.ml
  $ stop_dune_quiet

A lock directory overlay makes dune prepare a copy of a relative local source.
The overlay replaces one file; the other files, including those in nested,
underscore and dot directories, still come from the workspace directory.

  $ mkdir _overlay && cd _overlay
  $ make_foo_consumer
  $ mkdir -p _source/sub _source/_data _source/.hidden
  $ (cd _source && make_dune_project_with_package 3.25 foo)
  $ printf '(include_subdirs unqualified)\n(library (public_name foo))\n' > _source/dune
  $ echo 'let message = "original"' > _source/foo.ml
  $ echo 'let message = "bar " ^ Baz.message' > _source/bar.ml
  $ echo 'let message = "baz"' > _source/sub/baz.ml
  $ echo data > _source/_data/file
  $ echo hidden > _source/.hidden/file
  $ make_lockpkg foo <<'EOF'
  > (version 1.0)
  > (source (fetch (url "file://_source")))
  > (build (run false))
  > EOF
  $ make_lockpkg_file foo foo.ml <<'EOF'
  > let message = "overlay " ^ Bar.message
  > EOF
  $ dune build main.exe
  $ _build/default/main.exe
  overlay bar baz
  $ cat _build/_private/default/.dune-source/foo/source/_data/file
  data
  $ cat _build/_private/default/.dune-source/foo/source/.hidden/file
  hidden

Editing files that the overlay does not replace rebuilds the consumer, and the
overlay still wins over the file it replaces.

  $ echo 'let message = "baz edited"' > _source/sub/baz.ml
  $ echo 'let message = "foo edited"' > _source/foo.ml
  $ dune build main.exe
  $ _build/default/main.exe
  overlay bar baz edited

Adding and deleting a module under the overlay are picked up.

  $ echo 'let message = "extra"' > _source/sub/extra.ml
  $ echo 'let message = "bar " ^ Extra.message' > _source/bar.ml
  $ dune build main.exe
  $ _build/default/main.exe
  overlay bar extra
  $ rm _source/sub/extra.ml
  $ echo 'let message = "bar " ^ Baz.message' > _source/bar.ml
  $ dune build main.exe
  $ test ! -e _build/_private/default/.dune-source/foo/source/sub/extra.ml

The same holds in watch mode.

  $ start_dune
  $ build main.exe
  Success
  $ echo 'let message = "baz watched"' > _source/sub/baz.ml
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build main.exe
  Success
  $ _build/default/main.exe
  overlay bar baz watched
  $ stop_dune_quiet
  $ cd ..

A relative local archive is a workspace file as well.

  $ mkdir _archive && cd _archive
  $ make_foo_consumer
  $ mkdir _pkg
  $ (cd _pkg && make_dune_project_with_package 3.25 foo)
  $ echo '(library (public_name foo))' > _pkg/dune
  $ echo 'let message = "archived"' > _pkg/foo.ml
  $ tar cf foo.tar -C _pkg .
  $ make_lockpkg foo <<'EOF'
  > (version 1.0)
  > (source (fetch (url "file://foo.tar")))
  > (build (run false))
  > EOF
  $ dune build main.exe
  File "dune.lock/foo.pkg", line 2, characters 20-36:
  2 | (source (fetch (url "file://foo.tar")))
                          ^^^^^^^^^^^^^^^^
  Error: The local archive foo.tar is in the workspace.
  Hint: Use an absolute path to the archive, or extract it into a directory and
  use that directory as the source.
  [1]
