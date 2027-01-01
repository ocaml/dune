Error messages and stack traces when an optional library is hidden due to
unavailable dependencies (see #12544 and #19204).

Case 1: multi-hop transitive optional dependency chain (issue #12544).

  $ mkdir case1 && cd case1
  $ make_dune_project 3.20
  $ mkdir -p duniverse/logs/src
  $ cat > duniverse/logs/src/dune <<'EOF'
  > (library
  >  (name logs)
  >  (optional)
  >  (libraries missing_result))
  > EOF
  $ touch duniverse/logs/src/logs.ml
  $ mkdir -p duniverse/mirage/lib/runtime
  $ cat > duniverse/mirage/lib/runtime/dune <<'EOF'
  > (library
  >  (name mirage_runtime)
  >  (optional)
  >  (libraries logs))
  > EOF
  $ touch duniverse/mirage/lib/runtime/mirage_runtime.ml
  $ mkdir -p duniverse/mirage-solo5/src
  $ cat > duniverse/mirage-solo5/src/dune <<'EOF'
  > (library
  >  (name mirage_solo5)
  >  (optional)
  >  (libraries mirage_runtime))
  > EOF
  $ touch duniverse/mirage-solo5/src/mirage_solo5.ml
  $ mkdir -p duniverse/mirage-bootvar/solo5
  $ cat > duniverse/mirage-bootvar/solo5/dune <<'EOF'
  > (library
  >  (name mirage_bootvar_solo5)
  >  (optional)
  >  (libraries mirage_solo5))
  > EOF
  $ touch duniverse/mirage-bootvar/solo5/mirage_bootvar_solo5.ml
  $ cat > dune <<'EOF'
  > (executable
  >  (name main)
  >  (libraries mirage_bootvar_solo5))
  > EOF
  $ touch main.ml
  $ dune build ./main.exe
  File "dune", line 3, characters 12-32:
  3 |  (libraries mirage_bootvar_solo5))
                  ^^^^^^^^^^^^^^^^^^^^
  Error: Library "mirage_bootvar_solo5" in
  _build/default/duniverse/mirage-bootvar/solo5 is hidden (optional with
  unavailable dependencies).
  -> required by _build/default/.main.eobjs/native/dune__exe__Main.cmx
  -> required by _build/default/main.exe
  [1]
  $ cd ..

Case 2: optional library using a PPX with a missing runtime or transitive
dependency. The intermediate PPX libraries are part of the dependency stack
trace.

  $ mkdir case2 && cd case2
  $ make_dune_project 3.20
  $ mkdir ppx opt
  $ cat > ppx/dune <<'EOF'
  > (library
  >  (name my_ppx)
  >  (kind ppx_rewriter)
  >  (ppx_runtime_libraries missing_rt))
  > EOF
  $ touch ppx/my_ppx.ml
  $ cat > opt/dune <<'EOF'
  > (library
  >  (name opt_lib)
  >  (optional)
  >  (preprocess (pps my_ppx)))
  > EOF
  $ touch opt/opt_lib.ml
  $ cat > dune <<'EOF'
  > (executable
  >  (name main)
  >  (libraries opt_lib))
  > EOF
  $ touch main.ml
  $ dune build ./main.exe
  File "dune", line 3, characters 12-19:
  3 |  (libraries opt_lib))
                  ^^^^^^^
  Error: Library "opt_lib" in _build/default/opt is hidden (optional with
  unavailable dependencies).
  -> required by _build/default/.main.eobjs/native/dune__exe__Main.cmx
  -> required by _build/default/main.exe
  [1]

  $ mkdir helper
  $ cat > helper/dune <<'EOF'
  > (library
  >  (name ppx_helper)
  >  (libraries missing_dep))
  > EOF
  $ touch helper/ppx_helper.ml
  $ cat > ppx/dune <<'EOF'
  > (library
  >  (name my_ppx)
  >  (kind ppx_rewriter)
  >  (libraries ppx_helper))
  > EOF
  $ dune build ./main.exe
  File "dune", line 3, characters 12-19:
  3 |  (libraries opt_lib))
                  ^^^^^^^
  Error: Library "opt_lib" in _build/default/opt is hidden (optional with
  unavailable dependencies).
  -> required by _build/default/.main.eobjs/native/dune__exe__Main.cmx
  -> required by _build/default/main.exe
  [1]
  $ cd ..

Case 3: optional library using a PPX whose own dependencies have conflicting
virtual library implementations (multi-paragraph error with dependency paths).

  $ mkdir case3 && cd case3
  $ make_dune_project 3.20
  $ mkdir vlib impl1 impl2 ppx opt
  $ cat > vlib/dune <<'EOF'
  > (library
  >  (name vlib)
  >  (virtual_modules v))
  > EOF
  $ touch vlib/v.mli
  $ cat > impl1/dune <<'EOF'
  > (library
  >  (name impl1)
  >  (implements vlib))
  > EOF
  $ touch impl1/v.ml
  $ cat > impl2/dune <<'EOF'
  > (library
  >  (name impl2)
  >  (implements vlib))
  > EOF
  $ touch impl2/v.ml
  $ cat > ppx/dune <<'EOF'
  > (library
  >  (name conflict_ppx)
  >  (kind ppx_rewriter)
  >  (libraries impl1 impl2))
  > EOF
  $ touch ppx/conflict_ppx.ml
  $ cat > opt/dune <<'EOF'
  > (library
  >  (name opt_lib)
  >  (optional)
  >  (preprocess (pps conflict_ppx)))
  > EOF
  $ touch opt/opt_lib.ml
  $ cat > dune <<'EOF'
  > (executable
  >  (name main)
  >  (libraries opt_lib))
  > EOF
  $ touch main.ml
  $ dune build ./main.exe
  File "dune", line 3, characters 12-19:
  3 |  (libraries opt_lib))
                  ^^^^^^^
  Error: Library "opt_lib" in _build/default/opt is hidden (optional with
  unavailable dependencies).
  -> required by _build/default/.main.eobjs/native/dune__exe__Main.cmx
  -> required by _build/default/main.exe
  [1]
  $ cd ..

Case 4: optional library chain ending in a library disabled by enabled_if.

  $ mkdir case4 && cd case4
  $ make_dune_project 3.20
  $ mkdir outer mid inner
  $ cat > inner/dune <<'EOF'
  > (library
  >  (name inner)
  >  (enabled_if false))
  > EOF
  $ touch inner/inner.ml
  $ cat > mid/dune <<'EOF'
  > (library
  >  (name mid)
  >  (optional)
  >  (libraries inner))
  > EOF
  $ touch mid/mid.ml
  $ cat > outer/dune <<'EOF'
  > (library
  >  (name outer)
  >  (optional)
  >  (libraries mid))
  > EOF
  $ touch outer/outer.ml
  $ cat > dune <<'EOF'
  > (executable
  >  (name main)
  >  (libraries outer))
  > EOF
  $ touch main.ml
  $ dune build ./main.exe
  File "dune", line 3, characters 12-17:
  3 |  (libraries outer))
                  ^^^^^
  Error: Library "outer" in _build/default/outer is hidden (optional with
  unavailable dependencies).
  -> required by _build/default/.main.eobjs/native/dune__exe__Main.cmx
  -> required by _build/default/main.exe
  [1]
  $ cd ..

Case 5: optional public library depending on a private library (long
multi-sentence error).

  $ mkdir case5 && cd case5
  $ cat > dune-project <<'EOF'
  > (lang dune 3.20)
  > (package (name foo))
  > EOF
  $ mkdir priv pub
  $ cat > priv/dune <<'EOF'
  > (library
  >  (name priv))
  > EOF
  $ touch priv/priv.ml
  $ cat > pub/dune <<'EOF'
  > (library
  >  (name pub)
  >  (public_name foo)
  >  (optional)
  >  (libraries priv))
  > EOF
  $ touch pub/pub.ml
  $ cat > dune <<'EOF'
  > (executable
  >  (name main)
  >  (libraries foo))
  > EOF
  $ touch main.ml
  $ dune build ./main.exe
  File "dune", line 3, characters 12-15:
  3 |  (libraries foo))
                  ^^^
  Error: Library "foo" in _build/default/pub is hidden (optional with
  unavailable dependencies).
  -> required by _build/default/.main.eobjs/native/dune__exe__Main.cmx
  -> required by _build/default/main.exe
  [1]
  $ cd ..
