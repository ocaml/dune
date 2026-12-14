How ``.gitignore`` composes with the ``(files ...)`` stanza.

With ``(gitignore enable)``, ``:standard`` in ``(files ...)`` means all files
in the directory that are not matched by ``.gitignore``.

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > (gitignore enable)
  > EOF
  $ cat >.gitignore <<EOF
  > *.ignored
  > ignored_dune/dune
  > EOF

1. Default (no ``(files ...)`` stanza): behaves like ``(files :standard)``,
hiding gitignored files.

  $ mkdir default
  $ touch default/a.txt default/b.ignored
  $ cat >default/dune <<EOF
  > (rule
  >  (alias list)
  >  (deps (source_tree .))
  >  (action
  >   (bash "find -L . -type f | LC_ALL=C sort")))
  > EOF
  $ dune build @default/list
  ./a.txt
  ./dune

2. Refining ``:standard``: re-include a gitignored file while excluding another
file on top of ``.gitignore``.

  $ mkdir refine
  $ touch refine/a.txt refine/b.ignored refine/keep.ignored refine/extra.txt
  $ cat >refine/dune <<EOF
  > (files (:standard keep.ignored) \ extra.txt)
  > (rule
  >  (alias list)
  >  (deps (source_tree .))
  >  (action
  >   (bash "find -L . -type f | LC_ALL=C sort")))
  > EOF
  $ dune build @refine/list
  ./a.txt
  ./dune
  ./keep.ignored

3. Bypassing ``:standard`` with ``(files *)``: ignores ``.gitignore``
completely for files in that directory.

  $ mkdir override
  $ touch override/a.txt override/b.ignored override/c.ignored
  $ cat >override/dune <<EOF
  > (files *)
  > (rule
  >  (alias list)
  >  (deps (source_tree .))
  >  (action
  >   (bash "find -L . -type f | LC_ALL=C sort")))
  > EOF
  $ dune build @override/list
  ./a.txt
  ./b.ignored
  ./c.ignored
  ./dune

4. Controlling subdirectories from a parent ``dune`` file via
``(subdir ... (files ...))``.

  $ mkdir -p from_parent/refine from_parent/all
  $ touch from_parent/refine/a.txt from_parent/refine/b.ignored from_parent/refine/keep.ignored
  $ touch from_parent/all/a.txt from_parent/all/b.ignored
  $ cat >from_parent/dune <<EOF
  > (subdir refine
  >  (files :standard keep.ignored))
  > (subdir all
  >  (files *))
  > (rule
  >  (alias list)
  >  (deps (source_tree refine) (source_tree all))
  >  (action
  >   (bash "find -L refine all -type f | LC_ALL=C sort")))
  > EOF
  $ dune build @from_parent/list
  all/a.txt
  all/b.ignored
  refine/a.txt
  refine/keep.ignored

5. A gitignored ``dune`` file is skipped before ``(files ...)`` is evaluated,
even if a parent uses ``(subdir ... (files *))``.

  $ mkdir ignored_dune
  $ cat >ignored_dune/dune <<EOF
  > (this invalid dune file is never loaded
  > EOF
  $ touch ignored_dune/a.txt ignored_dune/b.ignored
  $ cat >dune <<EOF
  > (subdir ignored_dune
  >  (files *)
  >  (rule
  >   (alias list)
  >   (deps (source_tree .))
  >   (action
  >    (bash "find -L . -type f | LC_ALL=C sort"))))
  > EOF
  $ dune build @ignored_dune/list
  ./a.txt
  ./b.ignored
  ./dune
