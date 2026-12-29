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
  $ cp toolchain/assembler toolchain/assembler.exe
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

The programs that the dependency installs for itself should stay hidden from the
project, but it should find the assembler.

CR: It doesn't. It only gets the other exported variables.

  $ dune build @foo
  project: no assembler
  project: no internal
  project: include

Dune should also find it when it looks for a program itself, as it does for the C
compiler. On Windows, it looks for assembler.exe.

CR: It doesn't.

  $ cat > dune <<'EOF'
  > (rule
  >  (alias available)
  >  (action (echo "%{bin-available:assembler}\n")))
  > EOF
  $ dune build @available
  false
