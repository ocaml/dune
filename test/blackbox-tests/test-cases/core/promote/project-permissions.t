Both projects currently promote writable targets, even when the producing
project uses Dune language 3.26.

  $ umask 022
  $ echo '(lang dune 3.26)' > dune-workspace
  $ make_dune_project 3.25
  $ mkdir -p nested/src
  $ echo '(lang dune 3.26)' > nested/dune-project
  $ cat > dune <<'EOF'
  > (rule
  >  (mode (promote (into nested)))
  >  (action (write-file generated data)))
  > EOF
  $ cat > nested/src/dune <<'EOF'
  > (rule
  >  (mode promote)
  >  (action (write-file generated data)))
  > EOF
  $ dune build generated nested/src/generated
  $ dune_cmd stat permissions nested/generated
  644
  $ dune_cmd stat permissions nested/src/generated
  644

The installer needs to replace the promoted install file (#12540).

  $ mkdir package && cd package
  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (name foo)
  > (package (name foo) (allow_empty))
  > EOF
  $ dune build -p foo @install
  $ dune_cmd stat permissions foo.install
  644
  $ chmod -w foo.install
  $ dune install -p foo --create-install-files foo --prefix=$PWD/local
  Error: open(foo.install): Permission denied
  [1]
  $ dune_cmd stat permissions foo.install
  444

Substitution should preserve the permissions of generated files.

  $ cat > dune <<'EOF'
  > (rule
  >  (mode promote)
  >  (action (copy template generated)))
  > EOF
  $ echo '%%NAME%%' > template
  $ dune build --root . generated
  $ chmod -w generated
  $ dune subst
  Error: open(generated): Permission denied
  [1]
  $ cat generated
  %%NAME%%
  $ dune_cmd stat permissions generated
  444
