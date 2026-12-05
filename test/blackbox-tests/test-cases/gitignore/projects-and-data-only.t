Test ``(gitignore enabled|disabled)`` with nested projects, ``data_only_dirs``,
and ``vendored_dirs``.

1. Root project has ``(gitignore enabled)``, including inside ``data_only``
(and ``.t`` cram test) and ``vendored`` directories.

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

2. Nested project opting out (default is disabled):

  $ mkdir -p sub_opt_out sub_opt_in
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

3. Nested project also opting in inherits parent ``.gitignore`` and adds its own:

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

  $ dune build @sub_opt_out/list
  ./dune
  ./dune-project
  ./keep.txt
  ./not_ignored.tmp
  $ dune build @sub_opt_in/list
  ./.gitignore
  ./dune
  ./dune-project
  ./keep.txt

4. Root project disabled, nested project opting in:

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > EOF
  $ dune build @sub_opt_in/list
  ./.gitignore
  ./dune
  ./dune-project
  ./from_parent.tmp
  ./keep.txt
