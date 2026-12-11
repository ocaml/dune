Module artifact variables should find modules owned by melange.emit stanzas.

  $ make_melange_project 3.26 1.0
  $ cat > dune <<'EOF'
  > (include_subdirs qualified)
  > (library
  >  (name lib)
  >  (modules lib)
  >  (modes melange))
  > (melange.emit
  >  (target output)
  >  (modules main sub.nested))
  > (melange.emit
  >  (target disabled)
  >  (modules main)
  >  (enabled_if false))
  > EOF
  $ echo 'let value = 1' > lib.ml
  $ echo 'let value = 2' > main.ml
  $ echo 'val value : int' > main.mli
  $ mkdir sub
  $ echo 'let value = 3' > sub/nested.ml

Melange artifact variables resolve emit-owned modules in dune-file actions,
including qualified references, and build the referenced artifacts.

  $ cat >> dune <<'EOF'
  > (rule
  >  (alias artifacts)
  >  (action
  >   (progn
  >    (echo "%{cmj:main}\n")
  >    (echo "%{melange.cmi:main}\n")
  >    (echo "%{melange.cmt:main}\n")
  >    (echo "%{melange.cmti:main}\n")
  >    (echo "%{melange.cmj:main}\n")
  >    (echo "%{melange.cmi:sub.nested}\n")
  >    (echo "%{melange.cmj:sub.nested}\n"))))
  > EOF
  $ dune build @artifacts
  .output.mobjs/melange/melange__Main.cmj
  .output.mobjs/melange/melange__Main.cmi
  .output.mobjs/melange/melange__Main.cmt
  .output.mobjs/melange/melange__Main.cmti
  .output.mobjs/melange/melange__Main.cmj
  .output.mobjs/melange/melange__Sub__Nested.cmi
  .output.mobjs/melange/melange__Sub__Nested.cmj
  $ test -f _build/default/.output.mobjs/melange/melange__Main.cmj
  $ test -f _build/default/.output.mobjs/melange/melange__Sub__Nested.cmj

Module artifact lookup finds emit-owned modules alongside disjoint library
modules, without including disabled emit stanzas.

  $ dune build .output.mobjs/melange/melange__Main.{cmi,cmt,cmti}
  $ dune build '%{cmi:lib}'
  $ dune build '%{cmi:main}'
  $ dune build '%{cmt:main}'
  $ dune build '%{cmti:main}'
  $ dune build '%{cmi:sub.nested}'

Multiple emit stanzas selecting the same module must not crash artifact lookup.

  $ cat > dune <<'EOF'
  > (melange.emit
  >  (target first)
  >  (modules main))
  > (melange.emit
  >  (target second)
  >  (modules main))
  > EOF
  $ dune build '%{cmi:main}'
  File "command line", line 1, characters 0-11:
  Error: Module reference Main is ambiguous.
  [1]
