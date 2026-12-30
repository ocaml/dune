Linking a bytecode executable records where the compiler is installed. By
default, the header of the executable names ocamlrun by its absolute path, and
an executable that includes the runtime records the location of the standard
library. The link rule's cache key does not include that location, which is fine
while the compiler is outside the workspace: its absolute path is part of the
rule.

When the compiler is inside the build directory, as a locked compiler is, the
rule only refers to it by a path relative to the build directory. Two workspaces
in different directories then share the link rule in the shared cache, although
their executables differ.

The fake compiler below answers `-config` and pretends to compile a module. When
linking, it records the location of ocamlrun, unless it is told to search for
it with `-runtime-search enable`, or the location of the standard library for
`-output-complete-exe`.

  $ mkdir a && cd a
  $ make_lockdir
  $ cat >> ${source_lock_dir}/lock.dune <<EOF
  > (ocaml mycaml)
  > EOF
  $ make_lockpkg mycaml <<'EOF'
  > (version 0.0.1)
  > (build
  >  (system "\| chmod +x ocamlc
  >          "\| cat >mycaml.install <<EOF
  >          "\| bin: [ "ocamlc" ]
  >          "\| lib_root: [ "Makefile.config" {"ocaml/Makefile.config"} ]
  >          "\| EOF
  > ))
  > EOF
  $ make_lockpkg_file mycaml Makefile.config <<EOF
  > SUPPORTS_SHARED_LIBRARIES=true
  > EOF
  $ make_lockpkg_file mycaml ocamlc <<'EOF'
  > #!/bin/sh
  > here=$(cd "$(dirname "$0")" && pwd)
  > out=
  > compile=false
  > complete=false
  > runtime_search=fallback
  > prev=
  > for arg in "$@"; do
  >   case "$prev" in
  >     -o) out=$arg ;;
  >     -runtime-search) runtime_search=$arg ;;
  >   esac
  >   case "$arg" in
  >     -c) compile=true ;;
  >     -runtime-search)
  >       if [ -n "$FAKE_OCAMLC_NO_RUNTIME_ID" ]; then
  >         echo "ocamlc: unknown option '-runtime-search'." >&2
  >         exit 2
  >       fi ;;
  >     -output-complete-exe) complete=true ;;
  >     -config)
  >       cat <<CONFIG
  > version: 5.4.1
  > standard_library_default: $here/../lib/ocaml
  > standard_library: $here/../lib/ocaml
  > word_size: 64
  > os_type: Unix
  > ext_obj: .o
  > ext_asm: .s
  > ext_lib: .a
  > ext_dll: .so
  > CONFIG
  >       for var in ccomp_type architecture model system asm host target \
  >         bytecomp_c_compiler native_c_compiler native_pack_linker \
  >         default_executable_name exec_magic_number cmi_magic_number \
  >         cmo_magic_number cma_magic_number cmx_magic_number \
  >         cmxa_magic_number cmxs_magic_number cmt_magic_number \
  >         ast_impl_magic_number ast_intf_magic_number; do
  >         echo "$var: x"
  >       done
  >       if [ -z "$FAKE_OCAMLC_NO_RUNTIME_ID" ]; then
  >         echo "bytecode_runtime_id: 8100"
  >       fi
  >       exit 0 ;;
  >   esac
  >   prev=$arg
  > done
  > if $compile; then
  >   base=${out%.*}
  >   touch "$base.cmo" "$base.cmi" "$base.cmt" "$base.cmti"
  > elif $complete; then
  >   echo "stdlib: $(cd "$here/../lib/ocaml" && pwd)" > "$out"
  > elif [ "$runtime_search" = enable ]; then
  >   echo "runtime: searched for in PATH" > "$out"
  > else
  >   echo "runtime: $here/ocamlrun" > "$out"
  > fi
  > EOF

  $ make_dune_project 3.26
  $ cat >dune <<EOF
  > (executable
  >  (name main)
  >  (modes byte byte_complete))
  > EOF
  $ touch main.ml
  $ cd ..

The second workspace is an identical copy of the first one in another directory.

  $ cp -r a b

  $ show() {
  >   dune_cmd subst "$PWD" '$PWD' < $1/_build/default/main.bc
  >   dune_cmd subst "$PWD" '$PWD' < $1/_build/default/main.bc.exe
  > }

With the shared cache fully enabled, the first workspace links its executables
with its own compiler:

  $ export DUNE_CACHE_ROOT=$PWD/dune-cache
  $ (cd a && DUNE_CACHE=enabled dune build ./main.bc ./main.bc.exe)
  $ show a
  runtime: $PWD/a/_build/_private/default/.pkg/mycaml/target/bin/ocamlrun
  stdlib: $PWD/a/_build/_private/default/.pkg/mycaml/target/lib/ocaml

The second workspace should record the location of its own compiler. Currently
it restores the executables of the first workspace from the shared cache,
because the rules only know the compiler by its path relative to the build
directory:

  $ (cd b && DUNE_CACHE=enabled DUNE_TRACE=cache dune build ./main.bc ./main.bc.exe)
  $ show b
  runtime: $PWD/a/_build/_private/default/.pkg/mycaml/target/bin/ocamlrun
  stdlib: $PWD/a/_build/_private/default/.pkg/mycaml/target/lib/ocaml
  $ (cd b \
  >   && dune trace cat \
  >   | jq_dune -s 'cacheHitsMatching("^_build/default/main\\.bc(\\.exe)?$")')
  {
    "name": "hit",
    "target": "_build/default/main.bc"
  }
  {
    "name": "hit",
    "target": "_build/default/main.bc.exe"
  }

In the default mode of the shared cache, compiler commands are not shared, so
the second workspace links its own executables:

  $ rm -rf a/_build b/_build dune-cache
  $ (cd a && DUNE_CACHE=enabled-except-user-rules dune build ./main.bc ./main.bc.exe)
  $ (cd b && DUNE_CACHE=enabled-except-user-rules dune build ./main.bc ./main.bc.exe)
  $ show b
  runtime: $PWD/b/_build/_private/default/.pkg/mycaml/target/bin/ocamlrun
  stdlib: $PWD/b/_build/_private/default/.pkg/mycaml/target/lib/ocaml

A `-runtime-search` setting in `ocamlc_flags` is respected:

  $ cat >a/dune <<EOF
  > (executable
  >  (name main)
  >  (modes byte)
  >  (ocamlc_flags (:standard -runtime-search disable)))
  > EOF
  $ (cd a && DUNE_CACHE=disabled dune build ./main.bc)
  $ dune_cmd subst "$PWD" '$PWD' < a/_build/default/main.bc
  runtime: $PWD/a/_build/_private/default/.pkg/mycaml/target/bin/ocamlrun

Of the bytecode outputs, only executables have a header that runs ocamlrun, so
only they may be linked with `-runtime-search`:

  $ cat >a/dune <<EOF
  > (executable
  >  (name main)
  >  (modes byte (byte object)))
  > EOF
  $ (cd a && DUNE_CACHE=disabled dune build ./main.bc ./main.bc.o)
  $ (cd a && dune trace cat \
  >   | jq_dune -r 'processes | .args.process_args
  >     | select(index("-runtime-search")) | .[index("-o") + 1]')

A compiler that does not report `bytecode_runtime_id` must not be passed
`-runtime-search`, which it would reject:

  $ cat >a/dune <<EOF
  > (executable
  >  (name main)
  >  (modes byte))
  > EOF
  $ (cd a && FAKE_OCAMLC_NO_RUNTIME_ID=1 DUNE_CACHE=disabled dune build ./main.bc)
  $ dune_cmd subst "$PWD" '$PWD' < a/_build/default/main.bc
  runtime: $PWD/a/_build/_private/default/.pkg/mycaml/target/bin/ocamlrun
