Reproduce an internal error when building with --only-packages in a workspace
with an active lock directory and (package (dir ...)).

Only_packages removes package `a` from Dune_load.packages, while the private
library `helper` in `pkg_a` stays unmasked and Dune_project.exclusive_package
still resolves `pkg_a` to `a`. Compiling `helper` forces
Expander.visible_packages via Ocaml_runtime_env.toolchain, which crashes in
Package_universe.local_dependencies when looking up `a` in local_packages.

  $ mkdir -p dune.lock pkg_a pkg_b
  $ cat > dune-project <<EOF
  > (lang dune 3.21)
  > (package (name a) (dir pkg_a))
  > (package (name b) (dir pkg_b))
  > EOF
  $ cat > dune.lock/lock.dune <<EOF
  > (lang package 0.1)
  > EOF
  $ cat > pkg_a/dune <<EOF
  > (library (name helper))
  > EOF
  $ cat > pkg_a/helper.ml <<EOF
  > let x = 42
  > EOF
  $ cat > pkg_b/dune <<EOF
  > (executable
  >  (name main)
  >  (public_name main)
  >  (package b)
  >  (modes byte)
  >  (libraries helper))
  > EOF
  $ cat > pkg_b/main.ml <<EOF
  > let () = Printf.printf "%d\n" Helper.x
  > EOF

  $ dune build --only-packages b pkg_b/main.bc 2>&1 \
  >   | sed '/^Raised at/,/^-> required by/{/^-> required by/!d;}'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Map.find_exn: failed to find key", { key = "a"; keys = [ "b" ] })
  -> required by ("context-env", ())
  -> required by
     ("execute-rule",
      { targets =
          { root = In_build_dir "default/pkg_a/.helper.objs/byte"
          ; files = set { "helper.cmi"; "helper.cmo"; "helper.cmt" }
          ; dirs = set {}
          }
      ; info = Internal
      })
  -> required by ("stack-frame", ())
  -> required by
     ("build-file", In_build_dir "default/pkg_a/.helper.objs/byte/helper.cmi")
  -> required by
     ("build_file_selector",
      { dir = In_build_dir "default/pkg_a/.helper.objs/byte"
      ; predicate = Element (Glob "*.cmi")
      ; only_generated_files = false
      })
  -> required by ("Command.Args.memo", In_build_dir "default")
  -> required by
     ("execute-rule",
      { targets =
          { root = In_build_dir "default/pkg_b/.main.eobjs/byte"
          ; files = set { "dune__exe__Main.cmo"; "dune__exe__Main.cmt" }
          ; dirs = set {}
          }
      ; info =
          From_dune_file
            { pos_fname = "pkg_b/dune"
            ; start = { pos_lnum = 1; pos_bol = 0; pos_cnum = 0 }
            ; stop = { pos_lnum = 6; pos_bol = 72; pos_cnum = 92 }
            }
      })
  -> required by ("stack-frame", ())
  -> required by
     ("build-file",
      In_build_dir "default/pkg_b/.main.eobjs/byte/dune__exe__Main.cmo")
  -> required by
     ("execute-rule",
      { targets =
          { root = In_build_dir "default/pkg_b"
          ; files = set { "main.bc" }
          ; dirs = set {}
          }
      ; info =
          From_dune_file
            { pos_fname = "pkg_b/dune"
            ; start = { pos_lnum = 2; pos_bol = 12; pos_cnum = 19 }
            ; stop = { pos_lnum = 2; pos_bol = 12; pos_cnum = 23 }
            }
      })
  -> required by ("stack-frame", ())
  -> required by ("build-file", In_build_dir "default/pkg_b/main.bc")
  
  I must not crash.  Uncertainty is the mind-killer. Exceptions are the
  little-death that brings total obliteration.  I will fully express my cases. 
  Execution will pass over me and through me.  And when it has gone past, I
  will unwind the stack along its path.  Where the cases are handled there will
  be nothing.  Only I will remain.
  [1]
