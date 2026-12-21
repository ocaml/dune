Lock directory checks against the workspace, for each way a build can first
reach the lock directory: a locked package's install target, an unrelated
workspace target, and the creation of the build context.

Each build starts afresh and shows only the first line of its diagnostic.

  $ first_error() { { grep -m1 -E '^(Error|Internal error)' || true; } | cut -c1-60 | sed 's/ *$//'; }
  $ build() { rm -rf _build; dune build "$@" 2>&1 | first_error; }

A workspace package that is also an opaque package in the lock directory:

  $ make_lockdir
  $ make_lockpkg foo <<EOF
  > (version 0.0.1)
  > (build (run echo building foo))
  > EOF
  $ make_named_package_project foo 3.26
  $ echo '(rule (target x) (action (with-stdout-to x (echo x))))' > dune

Requesting the opaque package's install target directly, before anything
else has been built:

  $ build "$pkg_root/foo/target"

Building an unrelated workspace target:

  $ build ./x

A locked package depending on a package that is neither locked nor in the
workspace:

  $ (make_dune_project 3.26)
  $ echo '(depends missing)' | append_to_lockpkg foo

Through context creation only:

  $ build ./x
  Error: At least one package dependency is itself not present
  [1]

Through the locked package's install target:

  $ build "$pkg_root/foo/target"
  Error: At least one package dependency is itself not present
  [1]

The same two problems with the lock directory's compiler package, which is
resolved when the build context is created:

  $ echo '(ocaml mycaml)' >> ${source_lock_dir}/lock.dune
  $ make_lockpkg mycaml <<EOF
  > (version 0.0.1)
  > (depends missing)
  > (build (run echo building mycaml))
  > EOF
  $ rm ${source_lock_dir}/foo.pkg
  $ echo '(rule (alias foo) (action (echo foo)))' > dune
  $ build @foo
  Error: At least one package dependency is itself not present
  [1]

  $ sed -i.bak '/depends/d' ${source_lock_dir}/mycaml.pkg
  $ make_named_package_project mycaml 3.26
  $ build @foo
