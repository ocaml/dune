We try to load a module defined in a library with a dependency

  $ make_dune_project 3.3
  $ echo '(lang dune 3.3)' >dune-workspace

  $ mkdir foo
  $ cd foo

  $ cat >bar.ml <<EOF
  > let v = 42
  > EOF

  $ cat >foo.ml <<EOF
  > let foo = Bar.v + 42
  > EOF

The private top-module interface is inferred from the implementation, ignoring
the original interface even when it has an incompatible type.

  $ echo 'val foo : string' >foo.mli
  $ echo '(-w +42)' >flags.in

  $ cat >dune <<EOF
  > (library
  >  (libraries mydummylib)
  >  (flags :standard (:include flags.sexp))
  >  (name foo))
  > (rule
  >  (target flags.sexp)
  >  (deps flags.in)
  >  (action (copy %{deps} %{target})))
  > EOF

  $ cd ..

  $ mkdir mydummylib
  $ cd mydummylib
  $ cat >dune <<EOF
  > (library (name mydummylib))
  > EOF
  $ touch mydummylib.ml
  $ touch blabla.ml

  $ cd ..

  $ dune ocaml top-module foo/foo.ml
  #directory "$TESTCASE_ROOT/_build/default/.topmod/foo/foo.ml";;
  #directory "$TESTCASE_ROOT/_build/default/mydummylib/.mydummylib.objs/byte";;
  #load "$TESTCASE_ROOT/_build/default/mydummylib/mydummylib.cma";;
  #load "$TESTCASE_ROOT/_build/default/foo/.foo.objs/byte/foo__.cmo";;
  #load "$TESTCASE_ROOT/_build/default/foo/.foo.objs/byte/foo__Bar.cmo";;
  #load "$TESTCASE_ROOT/_build/default/.topmod/foo/foo.ml/foo.cmo";;
  open Foo__
  ;;

  $ ls _build/default/.topmod/foo/foo.ml
  foo.cmi
  foo.cmo
  foo__.cmi
  foo__Bar.cmi

  $ ls _build/default/mydummylib/.mydummylib.objs/byte/*.cmi
  _build/default/mydummylib/.mydummylib.objs/byte/mydummylib.cmi
  _build/default/mydummylib/.mydummylib.objs/byte/mydummylib__.cmi
  _build/default/mydummylib/.mydummylib.objs/byte/mydummylib__Blabla.cmi

  $ ls _build/default/mydummylib/*.cma
  _build/default/mydummylib/mydummylib.cma

  $ dune ocaml top-module $PWD/foo/foo.ml
  #directory "$TESTCASE_ROOT/_build/default/.topmod/foo/foo.ml";;
  #directory "$TESTCASE_ROOT/_build/default/mydummylib/.mydummylib.objs/byte";;
  #load "$TESTCASE_ROOT/_build/default/mydummylib/mydummylib.cma";;
  #load "$TESTCASE_ROOT/_build/default/foo/.foo.objs/byte/foo__.cmo";;
  #load "$TESTCASE_ROOT/_build/default/foo/.foo.objs/byte/foo__Bar.cmo";;
  #load "$TESTCASE_ROOT/_build/default/.topmod/foo/foo.ml/foo.cmo";;
  open Foo__
  ;;

Relative module paths are resolved from the directory where Dune was started.

  $ (cd foo &&
  >  unset INSIDE_DUNE &&
  >  dune ocaml top-module foo.ml)
  #directory "$TESTCASE_ROOT/_build/default/.topmod/foo/foo.ml";;
  #directory "$TESTCASE_ROOT/_build/default/mydummylib/.mydummylib.objs/byte";;
  #load "$TESTCASE_ROOT/_build/default/mydummylib/mydummylib.cma";;
  #load "$TESTCASE_ROOT/_build/default/foo/.foo.objs/byte/foo__.cmo";;
  #load "$TESTCASE_ROOT/_build/default/foo/.foo.objs/byte/foo__Bar.cmo";;
  #load "$TESTCASE_ROOT/_build/default/.topmod/foo/foo.ml/foo.cmo";;
  open Foo__
  ;;

Changing generated flags rebuilds the private module with the new flags.

  $ echo '(-w -42)' >foo/flags.in
  $ dune ocaml top-module foo/foo.ml > /dev/null
  $ dune trace cat | jq_dune -sc '
  > [.[] | processes
  >  | select(.args.target_files // []
  >           | any(endswith(".topmod/foo/foo.ml/foo.cmo")))
  >  | .args.process_args | map(select(. == "-42"))]'
  [["-42"]]

Changing the implementation rebuilds the private module too.

  $ echo 'let foo = Bar.v + 43' >foo/foo.ml
  $ dune ocaml top-module foo/foo.ml > /dev/null
  $ dune trace cat | jq_dune -s '
  > [.[] | processes
  >  | select(.args.target_files // []
  >           | any(endswith(".topmod/foo/foo.ml/foo.cmo")))] | length'
  1

An unchanged invocation does not recompile it.

  $ dune ocaml top-module foo/foo.ml > /dev/null
  $ dune trace cat | jq_dune -s '
  > [.[] | processes
  >  | select(.args.target_files // []
  >           | any(endswith(".topmod/foo/foo.ml/foo.cmo")))] | length'
  0
