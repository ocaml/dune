  $ dune build a
  Error: Dependency cycle between:
     _build/default/a
  -> _build/default/b
  -> _build/default/a
  [1]

This second example is slightly more complicated as we request result1
but the cycle doesn't involve result1. We must make sure the output
does show a cycle.

  $ dune build result1
  Error: Dependency cycle between:
     _build/default/input
  -> _build/default/result2
  -> _build/default/input
  -> required by _build/default/result1
  [1]

  $ dune build result1 --debug-dependency-path
  Error: Dependency cycle between:
     _build/default/input
  -> _build/default/result2
  -> _build/default/input
  -> required by _build/default/result1
  [1]

With --debug-memo-cycles, Dune includes internal frames and their inputs,
both in the cycle itself and in the path leading to it.

  $ dune build result1 --debug-memo-cycles
  Error: Dependency cycle between:
     execute-rule:
       { targets =
           { root = In_build_dir "default"
           ; files = set { "result1"; "result2" }
           ; dirs = set {}
           }
       ; info =
           From_dune_file
             { pos_fname = "dune"
             ; start = { pos_lnum = 7; pos_bol = 162; pos_cnum = 162 }
             ; stop = { pos_lnum = 9; pos_bol = 206; pos_cnum = 235 }
             }
       }
  -> _build/default/result2: ()
  -> build-file: In_build_dir "default/result2"
  -> execute-rule:
       { targets =
           { root = In_build_dir "default"
           ; files = set { "input" }
           ; dirs = set {}
           }
       ; info =
           From_dune_file
             { pos_fname = "dune"
             ; start = { pos_lnum = 11; pos_bol = 237; pos_cnum = 237 }
             ; stop = { pos_lnum = 11; pos_bol = 237; pos_cnum = 264 }
             }
       }
  -> _build/default/input: ()
  -> build-file: In_build_dir "default/input"
  -> execute-rule:
       { targets =
           { root = In_build_dir "default"
           ; files = set { "result1"; "result2" }
           ; dirs = set {}
           }
       ; info =
           From_dune_file
             { pos_fname = "dune"
             ; start = { pos_lnum = 7; pos_bol = 162; pos_cnum = 162 }
             ; stop = { pos_lnum = 9; pos_bol = 206; pos_cnum = 235 }
             }
       }
  -> required by _build/default/result1: ()
  -> required by build-file: In_build_dir "default/result1"
  [1]
