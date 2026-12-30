A dependency of the compiler can export the PATH of the programs that the
compiler runs. In opam-repository, ocaml-env-msvc64 does this for the assembler
and linker of Visual Studio.

  $ make_lockdir
  $ cat >> ${source_lock_dir}/lock.dune <<'EOF'
  > (ocaml ocaml-compiler)
  > EOF
  $ mkdir toolchain
  $ printf '#!/bin/sh\n' > toolchain/assembler
  $ chmod +x toolchain/assembler

A program that the compiler runs is also on the PATH of the system:

  $ mkdir system
  $ for dir in system toolchain; do
  >   cat > preprocessor.ml <<EOF
  > let () =
  >   prerr_endline "preprocessor: $dir";
  >   let source = open_in_bin Sys.argv.(1) in
  >   print_string (really_input_string source (in_channel_length source))
  > EOF
  >   ocamlc -o $dir/preprocessor.exe preprocessor.ml
  > done
  $ rm preprocessor.*
  $ export PATH="$PWD/system:$PATH"

  $ make_lockpkg toolchain <<EOF
  > (version 0.0.1)
  > (source (copy $(native_pwd)/toolchain))
  > (install (run sh -c "mkdir -p \$1 && cp assembler \$1/internal" install %{bin}))
  > (exported_env
  >  (+= PATH $(native_pwd)/toolchain)
  >  (= TOOLCHAIN_INCLUDE include))
  > EOF
  $ cat > find.sh <<'EOF'
  > for program in assembler internal; do
  >   if command -v $program > /dev/null; then
  >     echo "$1: found $program"
  >   else
  >     echo "$1: no $program"
  >   fi
  > done
  > echo "$1: $TOOLCHAIN_INCLUDE"
  > EOF
  $ make_lockpkg ocaml-compiler <<'EOF'
  > (version 5.5.2)
  > (depends toolchain)
  > (build (run sh find.sh compiler))
  > EOF
  $ mkdir -p ${source_lock_dir}/ocaml-compiler.files
  $ cp find.sh ${source_lock_dir}/ocaml-compiler.files
  $ make_dune_project 3.26
  $ cat > dune <<'EOF'
  > (rule
  >  (alias foo)
  >  (deps find.sh)
  >  (action (run sh find.sh project)))
  > EOF

  $ build_pkg ocaml-compiler
  compiler: found assembler
  compiler: found internal
  compiler: include

An ordinary rule should find neither the programs that the dependency exports for
the compiler, nor those that it installs for itself:

  $ dune build @foo
  project: no assembler
  project: no internal
  project: include

When Dune runs the compiler for the project, the compiler should find the
programs of the toolchain first, as in its own build.

CR: It finds those of the system.

  $ mkdir lib
  $ cat > lib/dune <<'EOF'
  > (library
  >  (name lib)
  >  (flags (:standard -pp preprocessor.exe)))
  > EOF
  $ echo 'let x = 1' > lib/lib.ml
  $ dune build ./lib/lib.cma
  preprocessor: system
