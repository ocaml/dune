In portable lockdir mode, locking a package whose depexts reference a
platform-specific package (present on Linux, absent on macOS) must not crash
with a Code_error when merging platform branches.

  $ mkrepo
  $ add_mock_repo_if_needed

  $ mkpkg linux-only 1.0.0
  $ mkpkg a 1.0.0 <<'EOF'
  > depexts: [
  >   ["libfoo"] { linux-only:installed }
  > ]
  > EOF

  $ cat > dune-project <<'EOF'
  > (lang dune 3.18)
  > (package
  >  (name x)
  >  (depends
  >   a
  >   (linux-only (= :os linux))))
  > EOF

  $ DUNE_CONFIG__PORTABLE_LOCK_DIR=enabled dune pkg lock
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Packages differ in a non-platform-specific field",
     { package_1 =
         { build_command = []
         ; install_command = []
         ; depends =
             [ { condition =
                   [ map { "arch" : "x86_64"; "os" : "linux" }
                   ; map { "arch" : "arm64"; "os" : "linux" }
                   ]
               ; value = []
               }
             ]
         ; depexts =
             [ { external_package_names = [ "libfoo" ]
               ; enabled_if =
                   Conditional
                     (Expr (Literal (template "%{pkg:linux-only:installed}")))
               }
             ]
         ; info =
             { name = "a"
             ; version = "1.0.0"
             ; dev = false
             ; avoid = false
             ; source = None
             ; extra_sources = []
             }
         ; exported_env = []
         ; enabled_on_platforms =
             [ map { "arch" : "x86_64"; "os" : "linux" }
             ; map { "arch" : "arm64"; "os" : "linux" }
             ]
         }
     ; package_2 =
         { build_command = []
         ; install_command = []
         ; depends =
             [ { condition = [ map { "arch" : "x86_64"; "os" : "macos" } ]
               ; value = []
               }
             ]
         ; depexts = []
         ; info =
             { name = "a"
             ; version = "1.0.0"
             ; dev = false
             ; avoid = false
             ; source = None
             ; extra_sources = []
             }
         ; exported_env = []
         ; enabled_on_platforms = [ map { "arch" : "x86_64"; "os" : "macos" } ]
         }
     })
  Raised at Stdune__Code_error.raise in file
    "otherlibs/stdune/src/code_error.ml", line 10, characters 30-62
  Called from Dune_pkg__Lock_dir.Pkg.merge_conditionals in file
    "src/dune_pkg/lock_dir.ml", lines 902-904, characters 6-56
  Called from Dune_pkg__Opam_solver.solve_lock_dir.(fun) in file
    "src/dune_pkg/opam_solver.ml", line 2445, characters 33-83
  Called from Stdlib__Map.Make.update in file "map.ml", line 292, characters
    18-28
  Called from Stdlib__Map.Make.fold in file "map.ml", line 334, characters
    19-42
  Called from Stdlib__List.fold_left in file "list.ml", line 125, characters
    24-34
  Called from Stdune__Result.map in file "otherlibs/stdune/src/result.ml", line
    43, characters 15-20
  Called from Fiber__Core.continue in file "src/fiber/src/core.ml", line 219,
    characters 33-42
  Called from Fiber__Core.apply_t in file "src/fiber/src/core.ml", line 374,
    characters 6-18
  
  I must not crash.  Uncertainty is the mind-killer. Exceptions are the
  little-death that brings total obliteration.  I will fully express my cases. 
  Execution will pass over me and through me.  And when it has gone past, I
  will unwind the stack along its path.  Where the cases are handled there will
  be nothing.  Only I will remain.
  [1]
  $ cat dune.lock/a.1.0.0.pkg
  cat: dune.lock/a.1.0.0.pkg: No such file or directory
  [1]
