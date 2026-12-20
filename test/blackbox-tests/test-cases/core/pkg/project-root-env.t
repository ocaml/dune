A project-root env stanza applies to workspace builds, but not to the same
source and rule built by a locked package's nested dune.

  $ make_named_package_project main 3.26 dep
  $ mkdir _source
  $ (cd _source && make_dune_project_with_package 3.25 dep)
  $ echo '(library (name warning) (public_name dep.warning))' > _source/dune
  $ echo 'let value = 42' > _source/warning.ml
  $ echo '(install (section share) (files probe))' >> _source/dune
  $ make_lockdir
  $ make_lockpkg dep <<EOF
  > (version 0.0.1)
  > (source (copy "$PWD/_source"))
  > (dune)
  > EOF

  $ cat > dune <<'EOF'
  > (env
  >  (_
  >   (flags (:standard -w -a+70 -warn-error +70))
  >   (env-vars (WORKSPACE_ONLY outer))))
  > (library (name warning))
  > EOF
  $ cp _source/warning.ml .
  $ probe='(rule (with-stdout-to probe (echo %{env:WORKSPACE_ONLY=unset})))'
  $ echo "$probe" >> dune
  $ echo "$probe" >> _source/dune
  $ dune build warning.cma 2>workspace-warning
  [1]
  $ grep -q '^Error (warning 70' workspace-warning
  $ dune build probe
  $ cat _build/default/probe
  outer
  $ build_pkg dep
  $ cat "$pkg_root/dep/target/share/dep/probe"
  unset
