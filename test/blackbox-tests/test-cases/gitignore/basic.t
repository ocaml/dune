Test core ``.gitignore`` behavior in Dune: files, directories, negation,
nested ``.gitignore`` files, and parity with ``git``.

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > (gitignore enable)
  > EOF

1. Ignored source artifacts do not conflict with build rules and ignored ``.ml``
files are not compiled as library modules.

  $ cat >.gitignore <<EOF
  > *.cma
  > *.xyz
  > broken.ml
  > EOF
  $ cat >good.ml <<EOF
  > let x = 42
  > EOF
  $ cat >broken.ml <<EOF
  > this is not valid ocaml syntax !!!
  > EOF
  $ touch mylib.cma foo.xyz
  $ cat >dune <<EOF
  > (library
  >  (name mylib)
  >  (wrapped false))
  > (rule (with-stdout-to foo.xyz (echo ok)))
  > EOF
  $ dune build
  $ cat _build/default/foo.xyz
  ok

2. Ignored directories are not scanned at all (even if they contain invalid
dune files), and a gitignored ``dune`` file is not loaded.

  $ mkdir -p ignored_dir skipped_dune
  $ cat >ignored_dir/dune <<EOF
  > (this is completely invalid dune syntax
  > EOF
  $ cat >skipped_dune/dune <<EOF
  > (this is also invalid dune syntax
  > EOF
  $ cat >>.gitignore <<EOF
  > ignored_dir/
  > !ignored_dir/dune
  > skipped_dune/dune
  > EOF
  $ dune build

3. Cross-check a complex tree (negations, wildcards, nested ``.gitignore``)
against ``git ls-files``!

  $ rm -rf .gitignore dune broken.ml good.ml mylib.cma foo.xyz ignored_dir skipped_dune
  $ GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null git init -q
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
  >  (target dune.files)
  >  (deps (source_tree .))
  >  (action
  >   (with-stdout-to %{target}
  >    (bash "find -L . -type f | sed 's|^./||' | grep -v '^dune[.]files$' | LC_ALL=C sort"))))
  > EOF
  $ dune build dune.files
  $ GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null git -c core.excludesFile=/dev/null -c core.quotepath=false ls-files --others --exclude-standard | LC_ALL=C sort > _build/git.files
  $ diff -u _build/git.files _build/default/dune.files
  $ cat _build/default/dune.files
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
