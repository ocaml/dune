How ``(gitignore enable|disable)`` interacts with ``data_only_dirs``,
``vendored_dirs``, ``.t`` cram directories, and nested ``dune-project`` files.

1. Root project with ``(gitignore enable)``: filtering applies inside
``data_only``, ``.t`` cram, and ``vendored`` directories.

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > (gitignore enable)
  > EOF
  $ cat >.gitignore <<EOF
  > *.tmp
  > EOF
  $ mkdir -p data vendor mytest.t
  $ touch data/keep.txt data/drop.tmp
  $ touch vendor/keep.txt vendor/drop.tmp
  $ touch mytest.t/run.t mytest.t/drop.tmp
  $ cat >dune <<EOF
  > (data_only_dirs data)
  > (vendored_dirs vendor)
  > (rule
  >  (alias list)
  >  (deps (source_tree data) (source_tree vendor) (source_tree mytest.t))
  >  (action
  >   (bash "find -L data vendor mytest.t -type f | LC_ALL=C sort")))
  > EOF
  $ dune build @list
  data/keep.txt
  mytest.t/run.t
  vendor/keep.txt

2. Nested project opting out (default is ``disable``): parent ``.gitignore``
rules do not apply inside it.

  $ mkdir sub_opt_out
  $ cat >sub_opt_out/dune-project <<EOF
  > (lang dune 3.26)
  > EOF
  $ touch sub_opt_out/keep.txt sub_opt_out/not_ignored.tmp
  $ cat >sub_opt_out/dune <<EOF
  > (rule
  >  (alias list)
  >  (deps (source_tree .))
  >  (action
  >   (bash "find -L . -type f | LC_ALL=C sort")))
  > EOF
  $ dune build @sub_opt_out/list
  ./dune
  ./dune-project
  ./keep.txt
  ./not_ignored.tmp

3. Nested project also opting in: inherits the parent's ``.gitignore`` rules
and layers its own ``.gitignore`` on top.

  $ mkdir sub_opt_in
  $ cat >sub_opt_in/dune-project <<EOF
  > (lang dune 3.26)
  > (gitignore enable)
  > EOF
  $ cat >sub_opt_in/.gitignore <<EOF
  > *.local
  > EOF
  $ touch sub_opt_in/keep.txt sub_opt_in/from_parent.tmp sub_opt_in/from_child.local
  $ cat >sub_opt_in/dune <<EOF
  > (rule
  >  (alias list)
  >  (deps (source_tree .))
  >  (action
  >   (bash "find -L . -type f | LC_ALL=C sort")))
  > EOF
  $ dune build @sub_opt_in/list
  ./.gitignore
  ./dune
  ./dune-project
  ./keep.txt

4. Root project disabled, nested project opting in: the root ``.gitignore`` is
not loaded, so ``from_parent.tmp`` becomes visible in ``sub_opt_in``, while
``sub_opt_in/.gitignore`` still ignores ``from_child.local``.

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > EOF
  $ dune build @sub_opt_in/list
  ./.gitignore
  ./dune
  ./dune-project
  ./from_parent.tmp
  ./keep.txt
