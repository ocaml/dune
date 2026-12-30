When a public name is implicit from the name, it should still be validated as a
public name.

  $ dune init lib 0 --public
  Error: "0" is an invalid library name.
  [1]
