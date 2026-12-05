Directory targets and ocaml/rocq/etc sources

  $ make_directory_targets_project 3.2

  $ cat >produce.sh <<EOF
  > mkdir sources
  > cd sources
  > echo "print_endline Foo.bar;;" > main.ml
  > echo "let bar = "hello world" > main.ml
  > EOF

  $ chmod +x produce.sh

  $ cat >dune <<EOF
  > (rule
  >  (targets (dir sources))
  >  (action (run ./produce.sh)))
  > (include_subdirs unqualified)
  > (executable (name main))
  > EOF

  $ dune exec ./main.exe
  File "dune", line 5, characters 18-22:
  5 | (executable (name main))
                        ^^^^
  Error: Module "Main" doesn't exist.
  [1]

Promoted directory targets under (include_subdirs unqualified) should also not
be treated as source subdirectories of the group. Currently, once the directory
target is promoted to disk, Dir_status.collect_group walks into it and pulls
its files into the library's module set on subsequent builds:

  $ mkdir promoted-include-subdirs; cd promoted-include-subdirs
  $ make_directory_targets_project 3.16
  $ cat >dune <<'EOF'
  > (include_subdirs unqualified)
  > (library (name foo))
  > (rule
  >  (mode promote)
  >  (deps (sandbox always))
  >  (targets (dir generated))
  >  (action
  >   (bash "mkdir generated && echo 'not valid ocaml !!!' > generated/bad.ml")))
  > EOF
  $ echo 'let x = 1' > foo.ml

  $ dune build @all
  $ dune build generated
  $ dune build @all 2>&1
  File "generated/bad.ml", line 2, characters 0-0:
  Error: Syntax error
  [1]

