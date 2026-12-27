Locked sandboxed rules should acquire locks before creating sandboxes so
waiting rules do not hold live sandbox slots or create idle sandboxes on disk.

  $ make_dune_project 3.24
  $ cat > dune <<'EOF'
  > (rule
  >  (target a)
  >  (locks m)
  >  (deps (sandbox always))
  >  (action (bash "echo a > a")))
  > (rule
  >  (target b)
  >  (locks m)
  >  (deps (sandbox always))
  >  (action (bash "echo b > b")))
  > EOF

  $ DUNE_CONFIG__BACKGROUND_SANDBOXES=disabled DUNE_TRACE=sandbox dune build -j 1 a b
  $ dune trace cat | jq -cs '[.[] | select(.cat == "sandbox") | .name]'
  ["create","extract","destroy","create","extract","destroy"]
