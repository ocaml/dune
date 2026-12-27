Reproduce dependency cycles when copy_files checks whether a missing path
under _doc_new/odoc or _doc_new/index is under a directory target.

  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package (name foo))
  > EOF

  $ cat > foo.ml <<EOF
  > let x = 1
  > EOF

  $ cat > dune <<EOF
  > (library (public_name foo))
  > (copy_files _doc_new/odoc/nonexistent/*)
  > EOF

  $ dune build @check
  File "dune", line 2, characters 12-39:
  2 | (copy_files _doc_new/odoc/nonexistent/*)
                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: Cannot find directory: _doc_new/odoc/nonexistent
  [1]

  $ cat > dune <<EOF
  > (library (public_name foo))
  > (copy_files _doc_new/index/nonexistent/*)
  > EOF

  $ dune build @check
  File "dune", line 2, characters 12-40:
  2 | (copy_files _doc_new/index/nonexistent/*)
                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: Cannot find directory: _doc_new/index/nonexistent
  [1]
