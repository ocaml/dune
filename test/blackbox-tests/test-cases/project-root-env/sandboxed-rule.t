Sandboxed actions see the sandboxed project root.

  $ mkdir -p proj/sub
  $ cat > proj/dune-project <<'EOF'
  > (lang dune 3.23)
  > EOF
  $ cat > proj/sub/dune <<'EOF'
  > (rule
  >  (target root.txt)
  >  (deps (sandbox always) %{project_root}/dune-project)
  >  (action
  >   (with-stdout-to %{target}
  >    (bash "test \"$DUNE_PROJECT_ROOT/sub\" = \"$PWD\" && cat \"$DUNE_PROJECT_ROOT/dune-project\""))))
  > EOF
  $ dune build --root proj sub/root.txt
  $ cat proj/_build/default/sub/root.txt
  (lang dune 3.23)

  $ make_two_context_workspace 3.23 alt
  $ dune build _build/default/proj/sub/root.txt _build/alt/proj/sub/root.txt
  $ cat _build/default/proj/sub/root.txt _build/alt/proj/sub/root.txt
  (lang dune 3.23)
  (lang dune 3.23)
