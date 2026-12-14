The ``(gitignore enable|disable)`` toggle in ``dune-project`` is opt-in and
available starting in Dune 3.26.

Attempting to use ``(gitignore enable)`` in an older Dune language version
fails with a version error.

  $ cat >dune-project <<EOF
  > (lang dune 3.25)
  > (gitignore enable)
  > EOF
  $ dune build
  File "dune-project", line 2, characters 0-18:
  2 | (gitignore enable)
      ^^^^^^^^^^^^^^^^^^
  Error: 'gitignore' is only available since version 3.26 of the dune language.
  Please update your dune-project file to have (lang dune 3.26).
  [1]

Without ``(gitignore enable)``, Dune 3.26 does not use ``.gitignore``.

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > EOF
  $ cat >.gitignore <<EOF
  > ignored.txt
  > ignored_dir/
  > EOF
  $ touch visible.txt ignored.txt
  $ mkdir ignored_dir
  $ touch ignored_dir/nested.txt
  $ cat >dune <<EOF
  > (rule
  >  (alias list)
  >  (deps (source_tree .))
  >  (action
  >   (bash "find -L . -type f | LC_ALL=C sort")))
  > EOF
  $ dune build @list
  ./.gitignore
  ./dune
  ./dune-project
  ./ignored.txt
  ./ignored_dir/nested.txt
  ./visible.txt

Explicit ``(gitignore disable)`` behaves the same way.

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > (gitignore disable)
  > EOF
  $ dune build @list
  ./.gitignore
  ./dune
  ./dune-project
  ./ignored.txt
  ./ignored_dir/nested.txt
  ./visible.txt

With ``(gitignore enable)``, ignored files and directories are excluded from
the source tree.

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > (gitignore enable)
  > EOF
  $ dune build @list
  ./.gitignore
  ./dune
  ./dune-project
  ./visible.txt
