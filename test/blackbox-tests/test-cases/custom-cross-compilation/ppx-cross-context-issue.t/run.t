# Using a ppx in a cross-compiled build context makes dune try to build the ppx
# in the target context instead of the host, then fail.
  $ dune build --debug-dependency-path
  File "lib/dune", line 3, characters 18-24:
  3 |  (preprocess (pps fooppx)))
                        ^^^^^^
  Error: Library "fooppx" in _build/cross-environment/ppx is hidden
  (unsatisfied 'enabled_if').
  -> required by ("ppx driver and flags(eager)", ())
  -> required by
     ("execute-rule",
      { targets =
          { root = In_build_dir "cross-environment/lib"
          ; files = set { "lib.pp.ml" }
          ; dirs = set {}
          }
      ; info =
          From_dune_file
            { pos_fname = "lib/dune"
            ; start = { pos_lnum = 3; pos_bol = 25; pos_cnum = 38 }
            ; stop = { pos_lnum = 3; pos_bol = 25; pos_cnum = 50 }
            }
      })
  -> required by _build/cross-environment/lib/lib.pp.ml
  -> required by ("build-file", In_build_dir "cross-environment/lib/lib.pp.ml")
  -> required by
     ("build_file_selector",
      { dir = In_build_dir "cross-environment/lib"
      ; predicate = True
      ; only_generated_files = false
      })
  -> required by alias lib/all (context cross-environment)
  -> required by
     ("build-alias", { dir = "cross-environment/lib"; name = "all" })
  -> required by alias default (context cross-environment)
  -> required by
     ("build-alias", { dir = "cross-environment"; name = "default" })
  [1]
