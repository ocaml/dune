Reproduce a bin-narrowing bug when a scoped package with [(dir ...)] uses
[(ocamllex ...)] or [(ocamlyacc ...)] with a locked OCaml compiler and no OCaml
tools on ambient PATH.

In a lock directory, [ocaml] is a meta-package that installs no binaries;
[ocamllex] and [ocamlyacc] are installed by the compiler package
([ocaml-base-compiler] / [ocaml-compiler]), a transitive dependency of [ocaml].
While [ocamlc]/[ocamldep]/etc. are resolved through [Ocaml_toolchain],
[Parser_generator_rules] resolves [ocamllex] and [ocamlyacc] through
[Super_context.resolve_program] -> [Pkg_rules.lock_dir_binaries], which is
narrowed to direct dependencies only ([Only { mypkg; ocaml }]).

  $ real_ocaml_bin=$(dirname "$(command -v ocamlc)")

  $ mkdir fake-compiler
  $ {
  >   echo '#!/bin/sh'
  >   echo "real_ocaml_bin='$real_ocaml_bin'"
  >   cat <<'EOF'
  > tool=$(basename "$0")
  > exec "$real_ocaml_bin/$tool" "$@"
  > EOF
  > } > fake-compiler/compiler
  $ chmod +x fake-compiler/compiler

  $ make_fake_compiler_lockdir \
  >   "ocamlc ocamlc.opt ocamldep ocamldep.opt ocamlmklib ocamlobjinfo ocamlopt ocamlopt.opt ocaml ocamllex ocamlyacc"
  $ make_lockpkg ocaml <<'EOF'
  > (version 5.2.1)
  > (depends ocaml-base-compiler)
  > EOF

Create a minimal PATH containing no OCaml tools (as in a pure Nix shell where
the compiler comes solely from the lock directory):

  $ mkdir .bin
  $ for cmd in sh mkdir cp chmod basename dirname dune; do
  >   ln -s "$(command -v "$cmd")" ".bin/$cmd"
  > done

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (package
  >  (name mypkg)
  >  (dir pkg)
  >  (depends ocaml))
  > EOF
  $ cat > dune <<'EOF'
  > (dirs (:standard \ fake-compiler .bin))
  > EOF

  $ mkdir pkg
  $ cat > pkg/dune <<'EOF'
  > (library
  >  (name plain)
  >  (public_name mypkg.plain)
  >  (modules plain)
  >  (modes byte))
  > 
  > (library
  >  (name mylib)
  >  (public_name mypkg)
  >  (modules mylib lexer parser)
  >  (modes byte))
  > 
  > (ocamllex lexer)
  > (ocamlyacc parser)
  > EOF
  $ cat > pkg/plain.ml <<'EOF'
  > let x = 42
  > EOF
  $ cat > pkg/lexer.mll <<'EOF'
  > { }
  > rule token = parse
  >   | _ { () }
  > EOF
  $ cat > pkg/parser.mly <<'EOF'
  > %token EOF
  > %start main
  > %type <unit> main
  > %%
  > main: EOF { () }
  > EOF
  $ cat > pkg/mylib.ml <<'EOF'
  > let () =
  >   ignore Lexer.token;
  >   ignore Parser.main
  > EOF

Compiling a regular OCaml library succeeds using [Ocaml_toolchain] from the
lock directory:

  $ PATH="$PWD/.bin" dune build pkg/plain.cma

However, [(ocamllex ...)] and [(ocamlyacc ...)] fail to find their tools from
the locked compiler:

  $ PATH="$PWD/.bin" dune build pkg/lexer.ml
  File "pkg/dune", line 13, characters 0-16:
  13 | (ocamllex lexer)
       ^^^^^^^^^^^^^^^^
  Error: Program ocamllex not found in the tree or in PATH
   (context: default)
  Hint: add a dependency on the package installing "ocamllex" to this package
  [1]

  $ PATH="$PWD/.bin" dune build pkg/parser.ml
  File "pkg/dune", line 14, characters 0-18:
  14 | (ocamlyacc parser)
       ^^^^^^^^^^^^^^^^^^
  Error: Program ocamlyacc not found in the tree or in PATH
   (context: default)
  Hint: add a dependency on the package installing "ocamlyacc" to this package
  [1]

Without [(dir pkg)], binary lookup is not narrowed and the same build succeeds
using the locked compiler's [ocamllex] and [ocamlyacc]:

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (package
  >  (name mypkg)
  >  (depends ocaml))
  > EOF
  $ PATH="$PWD/.bin" dune build pkg/mylib.cma
