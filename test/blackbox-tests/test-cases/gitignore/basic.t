Core ``.gitignore`` behavior in Dune: build artifacts, ignored source modules,
ignored directories, and ignored ``dune`` files.

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > (gitignore enable)
  > EOF

1. Ignored source artifacts do not conflict with build rules, and ignored
``.ml`` files are not compiled as library modules.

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

2. Ignored directories are not scanned at all (so ``!ignored_dir/dune`` cannot
revive a file inside ``ignored_dir/``), and a gitignored ``dune`` file is not
loaded even when its directory is visible.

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
