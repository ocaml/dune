----------------------------------------------------------------------------------
Testsuite for https://github.com/ocaml/dune/issues/3046
`dune init` should raise proper errors when syntactically invalid arguments
are given as parameters
----------------------------------------------------------------------------------

`dune init exe main --libs="str gsl"` returns an informative parsing error

  $ dune init exe main --libs="str gsl"
  Usage: dune init executable [--help] [OPTION]… NAME [PATH]
  dune: option '--libs': invalid element in list ('str gsl'): expected a valid
        dune atom
  [1]

`dune init lib foo --ppx="foo bar"` returns an informative parsing error

  $ dune init lib foo --ppx="foo bar"
  Usage: dune init library [--help] [OPTION]… NAME [PATH]
  dune: option '--ppx': invalid element in list ('foo bar'): expected a valid
        dune atom
  [1]

`dune init lib foo --public="some/invalid&name!"` returns an informative parsing error

  $ dune init lib foo --public="some/invalid&name!"
  Usage: dune init library [--help] [OPTION]… NAME [PATH]
  dune: option '--public': "some/invalid&name!" is an invalid library name.
  [1]
