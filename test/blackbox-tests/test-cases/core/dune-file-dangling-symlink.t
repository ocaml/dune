A dune file that is a dangling symbolic link is reported as an error.

  $ make_dune_project 3.25
  $ mkdir sub && ln -s missing sub/dune
  $ dune build
  Error: sub/dune: No such file or directory
  [1]
