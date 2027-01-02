Multiple runtime dependencies inside the same directory target should produce
a single copy of the directory, whether listed explicitly or matched by a glob.

  $ make_melange_project 3.24 0.1
  $ touch explicit.ml globbed.ml
  $ cat > dune <<'EOF'
  > (rule
  >  (target (dir assets))
  >  (action
  >   (bash "mkdir assets && echo a > assets/a.txt && echo b > assets/b.txt")))
  > (melange.emit
  >  (alias mel)
  >  (target explicit)
  >  (modules explicit)
  >  (emit_stdlib false)
  >  (runtime_deps ./assets/a.txt ./assets/b.txt))
  > (melange.emit
  >  (alias mel)
  >  (target globbed)
  >  (modules globbed)
  >  (emit_stdlib false)
  >  (runtime_deps (glob_files ./assets/*.txt)))
  > EOF

  $ dune build @mel
  $ cat _build/default/explicit/assets/{a,b}.txt
  a
  b
  $ cat _build/default/globbed/assets/{a,b}.txt
  a
  b
