Reproduce dependency cycles when copy_files checks whether a missing path
under a melange.emit target directory is under a directory target.

  $ make_melange_project 3.20 0.1

  $ cat > main.ml <<EOF
  > let x = 1
  > EOF

Case 1: copy_files in the melange.emit directory itself:

  $ cat > dune <<EOF
  > (melange.emit
  >  (target output)
  >  (modules main))
  > (copy_files output/nonexistent/*)
  > EOF

  $ dune build @melange
  File "dune", line 4, characters 12-32:
  4 | (copy_files output/nonexistent/*)
                  ^^^^^^^^^^^^^^^^^^^^
  Error: Cannot find directory: output/nonexistent
  [1]

Case 2: copy_files in a library depended on by melange.emit:

  $ mkdir bar

  $ cat > bar/bar.ml <<EOF
  > let x = 1
  > EOF

  $ cat > bar/dune <<EOF
  > (library
  >  (name bar)
  >  (modes melange))
  > (copy_files ../output/nonexistent/*)
  > EOF

  $ cat > dune <<EOF
  > (melange.emit
  >  (target output)
  >  (modules main)
  >  (libraries bar))
  > EOF

  $ dune build @melange
  File "bar/dune", line 4, characters 12-35:
  4 | (copy_files ../output/nonexistent/*)
                  ^^^^^^^^^^^^^^^^^^^^^^^
  Error: Cannot find directory: output/nonexistent
  [1]
