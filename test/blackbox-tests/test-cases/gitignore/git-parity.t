Cross-check Dune's ``.gitignore`` filtering against ``git ls-files`` on a tree
combining negations, wildcards, directory-only rules, ``**/``, and nested
``.gitignore`` files.

  $ GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null git init -q
  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > (gitignore enable)
  > EOF

Root ``.gitignore``:
- ignores ``_build/``, ``*.log``, ``*.tmp``, with ``!keep.log``
- ignores ``drop_dir/`` (and ``!drop_dir/cannot_revive.txt`` must not revive it)
- ignores anchored ``sub/anchored.txt`` and any ``**/cache/`` directory

  $ cat >.gitignore <<EOF
  > _build/
  > *.log
  > *.tmp
  > !keep.log
  > drop_dir/
  > !drop_dir/cannot_revive.txt
  > sub/anchored.txt
  > **/cache/
  > EOF

Nested ``sub/.gitignore`` re-includes ``*.tmp`` under ``sub/`` and ignores
``/local_only.txt`` only directly inside ``sub/`` (not ``sub/deep/``).

  $ mkdir -p drop_dir sub/deep sub/cache a/b/cache
  $ cat >sub/.gitignore <<EOF
  > !*.tmp
  > /local_only.txt
  > EOF

  $ touch root.txt root.log keep.log root.tmp
  $ touch drop_dir/cannot_revive.txt
  $ touch sub/anchored.txt sub/a.log sub/keep.log sub/ok.tmp sub/local_only.txt
  $ touch sub/deep/local_only.txt sub/deep/ok.tmp
  $ touch sub/cache/x a/b/cache/y

  $ cat >dune <<EOF
  > (rule
  >  (alias list)
  >  (deps (source_tree .))
  >  (action
  >   (bash "find -L . -type f | sed 's|^./||' | LC_ALL=C sort")))
  > EOF

Dune's visible source files:

  $ dune build @list
  .gitignore
  dune
  dune-project
  keep.log
  root.txt
  sub/.gitignore
  sub/deep/local_only.txt
  sub/deep/ok.tmp
  sub/keep.log
  sub/ok.tmp

``git ls-files`` produces the exact same list:

  $ GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null \
  >   git -c core.excludesFile=/dev/null -c core.quotepath=false \
  >   ls-files --others --exclude-standard | LC_ALL=C sort
  .gitignore
  dune
  dune-project
  keep.log
  root.txt
  sub/.gitignore
  sub/deep/local_only.txt
  sub/deep/ok.tmp
  sub/keep.log
  sub/ok.tmp
