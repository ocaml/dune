The compiler of the lock directory is on the PATH of actions. Since OCaml 5.3,
the package named by [(ocaml ..)] is empty and its dependency [ocaml-compiler]
installs the binaries.

  $ ocamlc -config > config
  $ mkdir system
  $ cat > system/ocamlc <<EOF
  > #!/bin/sh
  > cat $PWD/config
  > EOF
  $ chmod +x system/ocamlc
  $ export PATH="$PWD/system:$PATH"

  $ make_lockdir
  $ cat >> ${source_lock_dir}/lock.dune <<EOF
  > (ocaml ocaml-base-compiler)
  > EOF
  $ make_lockpkg ocaml-base-compiler <<EOF
  > (version 5.5.2)
  > (depends ocaml-compiler)
  > EOF
  $ make_lockpkg ocaml-compiler <<EOF
  > (version 5.5.2)
  > (depends other)
  > (source (copy $PWD/system))
  > (install
  >  (progn
  >   (run mkdir -p %{bin})
  >   (run cp ocamlc %{bin}/ocamlc)))
  > EOF
  $ make_lockpkg other <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/system))
  > (install
  >  (progn
  >   (run mkdir -p %{bin})
  >   (run cp ocamlc %{bin}/other)))
  > EOF
  $ make_dune_project 3.26
  $ cat > dune <<EOF
  > (rule
  >  (alias foo)
  >  (action (system "command -v ocamlc; command -v other || echo no other")))
  > EOF

The compiler should come from the lock directory. Its dependencies that aren't
compilers should stay hidden.

  $ DUNE_CONFIG__SYS_OCAML_VERSION=5.5.2 dune build @foo 2>&1 | censor
  $PWD/_build/_private/default/.pkg/ocaml-compiler/target/bin/ocamlc
  no other

A dependency of the compiler can export the PATH of the programs that the
compiler runs. In opam-repository, ocaml-env-msvc64 does this for the assembler
and linker of Visual Studio.

  $ mkdir toolchain
  $ cat > toolchain/assembler <<'EOF'
  > #!/bin/sh
  > EOF
  $ chmod +x toolchain/assembler
  $ make_lockpkg toolchain <<EOF
  > (version 0.0.1)
  > (exported_env
  >  (+= PATH $PWD/toolchain)
  >  (= TOOLCHAIN_INCLUDE include))
  > EOF
  $ make_lockpkg ocaml-compiler <<EOF
  > (version 5.5.2)
  > (depends other toolchain)
  > (source (copy $PWD/system))
  > (build (system "command -v assembler"))
  > (install
  >  (progn
  >   (run mkdir -p %{bin})
  >   (run cp ocamlc %{bin}/ocamlc)))
  > EOF
  $ cat > dune <<'EOF'
  > (rule
  >  (alias foo)
  >  (action
  >   (system "\| command -v assembler || echo no assembler
  >           "\| echo $TOOLCHAIN_INCLUDE
  >   )))
  > EOF

CR: The build of the compiler finds the program, but the project doesn't. It
only gets the other exported variables.

  $ DUNE_CONFIG__SYS_OCAML_VERSION=5.5.2 dune build @foo 2>&1 | censor
  $PWD/toolchain/assembler
  no assembler
  include
