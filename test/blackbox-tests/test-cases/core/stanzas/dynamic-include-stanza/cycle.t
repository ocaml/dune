Detects cycles in dynamic include stanzas.


  $ make_dune_project 3.14

  $ mkdir a b

  $ cat >a/dune<<EOF
  > (dynamic_include ../b/dune)
  > EOF

  $ cat >b/dune<<EOF
  > (dynamic_include ../a/dune)
  > EOF

  $ dune build
  Error: Dependency cycle between:
     Computing directory contents of _build/default/a
  -> dynamic_include a/dune in directory b
  -> Computing directory contents of _build/default/b
  -> dynamic_include b/dune in directory a
  -> Computing directory contents of _build/default/a
  -> required by alias default
  [1]
