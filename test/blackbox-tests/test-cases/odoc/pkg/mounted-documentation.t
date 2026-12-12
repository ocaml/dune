Automatic documentation installation and generated documentation consume the
source/package inventories of a mount.

  $ make_dune_project 3.26
  $ make_lockdir
  $ mkdir _source
  $ cat > _source/dune-project <<'EOF'
  > (lang dune 3.25)
  > (package (name foo))
  > (package (name omitted))
  > EOF
  $ echo '(library (public_name foo))' > _source/dune
  $ echo 'let value = 42' > _source/foo.ml
  $ make_dune_source_lockpkg native foo "$PWD/_source"
  $ echo '(rule (alias foo) (deps (package foo)) (action (progn)))' > dune
  $ dune build @foo

Adding documentation invalidates the existing installation inventories.

  $ echo 'package readme' > _source/README.md
  $ echo 'package license' > _source/LICENSE
  $ echo '{0 Guide}' > _source/guide.mld
  $ echo '(documentation (package foo) (mld_files guide))' >> _source/dune
  $ cat >> dune <<'EOF'
  > (rule
  >  (target readme)
  >  (action (copy %{pkg:foo:doc:README.md} %{target})))
  > EOF
  $ dune build readme @_build/default/.pkg/foo/doc
  $ cat _build/default/readme
  package readme
  $ test -f _build/default/_doc/_html/foo/guide.html
  $ dune build @foo
  $ echo 'updated readme' > _source/README.md
  $ dune build readme
  $ cat _build/default/readme
  updated readme

Building the workspace's @doc must not run the mounted project's doc alias.

  $ echo '(rule (alias doc) (action (run false)))' >> _source/dune
  $ dune build @doc
