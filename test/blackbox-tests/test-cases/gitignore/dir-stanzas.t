How ``.gitignore`` composes with directory stanzas: ``(dirs ...)``,
``(data_only_dirs ...)``, ``(vendored_dirs ...)``, and virtual ``(subdir ...)``.

With ``(gitignore enable)``, ``:standard`` in ``(dirs ...)`` excludes
gitignored directories, while explicit stanzas can still include them.

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > (gitignore enable)
  > EOF
  $ cat >.gitignore <<EOF
  > *.ignored
  > ignored_dir/
  > included_dir/
  > data_dir/
  > vendor_dir/
  > gen_dir/
  > EOF

1. ``(dirs :standard included_dir)`` re-includes ``included_dir/`` while keeping
``ignored_dir/`` excluded. Inside ``included_dir/``, ``.gitignore`` still
filters files.

  $ mkdir -p d_refine/ignored_dir d_refine/included_dir
  $ touch d_refine/ignored_dir/f.txt
  $ touch d_refine/included_dir/f.txt d_refine/included_dir/g.ignored
  $ cat >d_refine/dune <<EOF
  > (dirs :standard included_dir)
  > (rule
  >  (alias list)
  >  (deps (source_tree .))
  >  (action
  >   (bash "find -L . -type f | LC_ALL=C sort")))
  > EOF
  $ dune build @d_refine/list
  ./dune
  ./included_dir/f.txt

2. ``(dirs *)`` bypasses ``.gitignore`` for subdirectories in that directory,
while ``.gitignore`` still filters files inside them.

  $ mkdir -p d_all/ignored_dir d_all/included_dir
  $ touch d_all/ignored_dir/f.txt d_all/ignored_dir/g.ignored
  $ touch d_all/included_dir/f.txt d_all/included_dir/g.ignored
  $ cat >d_all/dune <<EOF
  > (dirs *)
  > (rule
  >  (alias list)
  >  (deps (source_tree .))
  >  (action
  >   (bash "find -L . -type f | LC_ALL=C sort")))
  > EOF
  $ dune build @d_all/list
  ./dune
  ./ignored_dir/f.txt
  ./included_dir/f.txt

3. ``(data_only_dirs ...)`` and ``(vendored_dirs ...)`` explicitly include
matching directories even when gitignored, while still filtering files inside
them.

  $ mkdir -p d_status/data_dir d_status/vendor_dir
  $ touch d_status/data_dir/d.txt d_status/data_dir/d.ignored
  $ touch d_status/vendor_dir/v.txt d_status/vendor_dir/v.ignored
  $ cat >d_status/dune <<EOF
  > (data_only_dirs data_dir)
  > (vendored_dirs vendor_dir)
  > (rule
  >  (alias list)
  >  (deps (source_tree .))
  >  (action
  >   (bash "find -L . -type f | LC_ALL=C sort")))
  > EOF
  $ dune build @d_status/list
  ./data_dir/d.txt
  ./dune
  ./vendor_dir/v.txt

4. Virtual ``(subdir gen_dir ...)`` still generates targets even when
``gen_dir/`` on disk is gitignored (and stale on-disk files in ``gen_dir/``
remain invisible).

  $ mkdir -p d_virtual/gen_dir
  $ touch d_virtual/gen_dir/stale.txt
  $ cat >d_virtual/dune <<EOF
  > (subdir gen_dir
  >  (rule (with-stdout-to generated.txt (echo hello))))
  > (rule
  >  (alias list)
  >  (deps (source_tree .))
  >  (action
  >   (bash "find -L . -type f | LC_ALL=C sort")))
  > EOF
  $ dune build @d_virtual/list d_virtual/gen_dir/generated.txt
  ./dune
  $ cat _build/default/d_virtual/gen_dir/generated.txt
  hello
