Changing the dependencies of a local pin should invalidate the automatic
lock even when the URL and version stay the same.

  $ mkrepo
  $ add_mock_repo_if_needed
  $ mkpkg b 0.1
  $ mkpkg c 0.2
  $ make_project_pinned_to_foo
  $ mkdir _foo
  $ depends_on () {
  >   cat >_foo/foo.opam <<EOF
  > opam-version: "2.0"
  > depends: [ "$1" ]
  > EOF
  > }
  $ depends_on b
  $ enable_pkg
  $ lock=_build/_private/default/.lock/dune.lock
  $ show_deps () { (cd "$lock" && printf '%s\n' [bc].*.pkg); }
  $ start_dune
  $ build "$lock"
  Success
  $ show_deps
  b.0.1.pkg

A source-only edit leaves the lock unchanged.

  $ echo 'let x = 1' > _foo/foo.ml
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build "$lock"
  Success
  $ show_deps
  b.0.1.pkg

CR: The second dependency should replace the first while the server is
still running. Currently only a new process sees the change.

  $ depends_on c
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build "$lock"
  Success
  $ show_deps
  b.0.1.pkg
  $ stop_dune_quiet
  $ dune build "$lock"
  $ show_deps
  c.0.2.pkg
