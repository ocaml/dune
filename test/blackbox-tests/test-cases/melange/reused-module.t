Test error message for modules belonging to melange.emit and another stanza

  $ make_melange_project 3.8 0.1

  $ cat > dune <<EOF
  > (library
  >  (name lib)
  >  (modes melange))
  > (melange.emit
  >  (emit_stdlib false)
  >  (target output))
  > EOF

  $ cat > main.ml <<EOF
  > let () =
  >   print_endline "hello"
  > EOF

  $ dune build output/main.js
  File "dune", line 1, characters 0-0:
  Error: Module "Main" is used in several stanzas:
  - dune:1
  - dune:4
  To fix this error, you must specify explicit "modules" fields so that each
  module belongs to only one stanza. Stanzas without an explicit "modules"
  field use all modules in the directory by default. This applies to library,
  executable, executables, test, tests, and melange.emit stanzas.
  [1]

Two melange.emit stanzas in the same directory both use Main by default.

  $ cat > dune <<EOF
  > (melange.emit
  >  (target first)
  >  (emit_stdlib false))
  > (melange.emit
  >  (target second)
  >  (emit_stdlib false))
  > EOF

  $ dune build first/main.js
  File "dune", line 1, characters 0-0:
  Error: Module "Main" is used in several stanzas:
  - dune:1
  - dune:4
  To fix this error, you must specify explicit "modules" fields so that each
  module belongs to only one stanza. Stanzas without an explicit "modules"
  field use all modules in the directory by default. This applies to library,
  executable, executables, test, tests, and melange.emit stanzas.
  [1]

With disjoint module lists, the first emit stanza can still share Main with
an OCaml executable.

  $ touch other.ml
  $ cat > dune <<EOF
  > (executable (name main) (modules main))
  > (melange.emit (target first) (modules main) (emit_stdlib false))
  > (melange.emit (target second) (modules other) (emit_stdlib false))
  > EOF

  $ dune build main.exe first/main.js second/other.js
