Setting the compiler in the lock directory

We need some data for ocamlc -config

  $ mkdir stdlib && touch stdlib/Makefile.config

  $ cat >ocaml.config <<EOF
  > version: 4.14.1
  > standard_library_default: $PWD/stdlib
  > standard_library: $PWD/stdlib
  > ccomp_type: cc
  > c_compiler: clang
  > ocamlc_cflags: -O2 -fno-strict-aliasing -fwrapv -pthread
  > ocamlc_cppflags: -D_FILE_OFFSET_BITS=64
  > ocamlopt_cflags: -O2 -fno-strict-aliasing -fwrapv -pthread
  > ocamlopt_cppflags: -D_FILE_OFFSET_BITS=64
  > bytecomp_c_compiler: clang -O2 -fno-strict-aliasing -fwrapv -pthread   -D_FILE_OFFSET_BITS=64
  > native_c_compiler: clang -O2 -fno-strict-aliasing -fwrapv -pthread   -D_FILE_OFFSET_BITS=64
  > bytecomp_c_libraries: -lm  -lpthread
  > native_c_libraries: -lm
  > native_pack_linker: ld -r -o
  > architecture: amd64
  > model: default
  > int_size: 63
  > word_size: 64
  > system: macosx
  > asm: fake
  > asm_cfi_supported: true
  > with_frame_pointers: false
  > ext_exe:
  > ext_obj: .o
  > ext_asm: .s
  > ext_lib: .a
  > ext_dll: .so
  > os_type: Unix
  > default_executable_name: a.out
  > systhread_supported: true
  > host: x86_64-apple-darwin
  > target: x86_64-apple-darwin
  > flambda: false
  > safe_string: true
  > default_safe_string: true
  > flat_float_array: true
  > function_sections: false
  > afl_instrument: false
  > windows_unicode: false
  > supports_shared_libraries: true
  > naked_pointers: true
  > exec_magic_number: Caml1999X031
  > cmi_magic_number: Caml1999I031
  > cmo_magic_number: Caml1999O031
  > cma_magic_number: Caml1999A031
  > cmx_magic_number: Caml1999Y031
  > cmxa_magic_number: Caml1999Z031
  > ast_impl_magic_number: Caml1999M031
  > ast_intf_magic_number: Caml1999N031
  > cmxs_magic_number: Caml1999D031
  > cmt_magic_number: Caml1999T031
  > linear_magic_number: Caml1999L031
  > EOF

This is the directory for our fake OCaml the test shouldn't observe. We can't
use the system OCaml for this.

  $ mkdir shadowsystemocaml
  $ cat >shadowsystemocaml/ocamlc <<EOF
  > #!/usr/bin/env sh
  > cat ocaml.config
  > EOF
  $ chmod +x shadowsystemocaml/ocamlc
  $ export PATH="$PWD/shadowsystemocaml:$PATH"

Now we finally make the OCaml package for testing through the lock file:

  $ make_lockdir
  $ cat >> ${source_lock_dir}/lock.dune <<EOF
  > (ocaml mycaml)
  > EOF
  $ make_lockpkg mycaml <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/mycamlsources))
  > (build
  >  (system "\| cat >mycaml.install <<EOF
  >          "\| bin: [ "ocamlc" ]
  >          "\| EOF
  > ))
  > EOF

  $ make_dune_project 3.26

  $ mkdir mycamlsources
  $ cat >mycamlsources/ocamlc <<EOF
  > #!/usr/bin/env sh
  > cat $PWD/ocaml.config
  > EOF
  $ chmod +x mycamlsources/ocamlc

  $ cat >dune <<EOF
  > (dirs :standard \ mycamlsources shadowsystemocaml stdlib)
  > (rule
  >  (alias foo)
  >  (action (system "command -v ocamlc foo")))
  > EOF

This should display the ocaml from the lock file rather than shadowsystemocaml

  $ DUNE_CONFIG__SYS_OCAML_VERSION=4.14.1 dune build @foo 2>&1 | censor
  $PWD/_build/default/.pkg/mycaml/_install/bin/ocamlc

A locked compiler package with a .files overlay must not form a dependency cycle
when a dune file evaluates %{ocaml_version} in a top-level enabled_if stanza.

  $ make_dune_project 3.26
  $ make_lockpkg_file mycaml marker <<EOF
  > overlay-present
  > EOF
  $ make_lockpkg mycaml <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/mycamlsources))
  > (build
  >  (system "\| test -f marker
  >          "\| cat >mycaml.install <<EOF
  >          "\| bin: [ "ocamlc" ]
  >          "\| EOF
  > ))
  > EOF
  $ mkdir sub
  $ cat >sub/dune <<EOF
  > (enabled_if (= %{ocaml_version} 4.14.1)
  >  (rule
  >   (alias bar)
  >   (action (echo "enabled-ok\n"))))
  > EOF
  $ DUNE_CONFIG__SYS_OCAML_VERSION=4.14.1 dune build @sub/bar
  enabled-ok
  $ rm -r sub

The compiler's auxiliary tools can live in a transitive compiler package, as
with the ocaml / ocaml-base-compiler / ocaml-compiler split. They must remain
available to both scoped workspace packages and mounted projects, without an
ambient OCaml installation.

  $ cat >mycamlsources/ocamllex <<'EOF'
  > #!/bin/sh
  > while test "$1" != -o; do shift; done
  > printf 'let source = "managed lexer"\n' > "$2"
  > EOF
  $ cat >mycamlsources/ocamlyacc <<'EOF'
  > #!/bin/sh
  > printf 'let source = "managed parser"\n' > "${1%.mly}.ml"
  > printf 'val source : string\n' > "${1%.mly}.mli"
  > EOF
  $ printf '#!/bin/sh\necho managed toplevel\n' >mycamlsources/ocaml
  $ cp mycamlsources/ocaml mycamlsources/compiler-private-tool
  $ chmod +x mycamlsources/ocamllex mycamlsources/ocamlyacc \
  >   mycamlsources/ocaml mycamlsources/compiler-private-tool
  $ make_lockpkg ocaml-compiler <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/mycamlsources))
  > (build
  >  (write-file ocaml-compiler.install
  >   "bin: [ \"ocaml\" \"ocamllex\" \"ocamlyacc\" \"compiler-private-tool\" ]"))
  > EOF
  $ make_lockpkg mycaml <<EOF
  > (version 0.0.1)
  > (depends ocaml-compiler)
  > (source (copy $PWD/mycamlsources))
  > (build (write-file mycaml.install "bin: [ \"ocamlc\" ]"))
  > EOF

Keep only the tools needed to build the fake compiler on PATH.

  $ mkdir _path
  $ for tool in dune sh bash cat mkdir cp chmod grep; do
  >   ln -s "$(command -v "$tool")" "_path/$tool"
  > done
  $ export PATH="$PWD/_path"
  $ cat >dune <<'EOF'
  > (dirs :standard \ mycamlsources shadowsystemocaml stdlib)
  > (ocamllex lexer)
  > (ocamlyacc parser)
  > (rule
  >  (deps lexer.mll parser.mly)
  >  (action (with-stdout-to toplevel-output (run ocaml))))
  > (rule
  >  (deps lexer.mll parser.mly)
  >  (action
  >   (with-stdout-to private-available
  >    (echo %{bin-available:compiler-private-tool}))))
  > EOF
  $ echo 'rule token = parse | eof { () }' >lexer.mll
  $ cat >parser.mly <<'EOF'
  > %token EOF
  > %start main
  > %type <unit> main
  > %%
  > main: EOF { () }
  > EOF

An ambient copy must not replace the selected compiler's tools. The compiler
also remains available without an explicit package dependency on it. Change the
generator inputs before each build so all four rules must run again.

  $ for tool in ocaml ocamllex ocamlyacc; do
  >   printf '#!/bin/sh\nexit 42\n' >"_path/$tool"
  >   chmod +x "_path/$tool"
  > done
  $ rebuild() {
  >   echo >>lexer.mll && echo >>parser.mly
  >   dune build lexer.ml parser.ml toplevel-output private-available
  >   dune trace cat | grep -c '"name":"start".*ocaml-compiler/_install/bin/ocaml'
  >   cat _build/default/lexer.ml _build/default/parser.ml \
  >     _build/default/toplevel-output _build/default/private-available
  > }

A package scoped to the directory sees the tools of the transitive compiler
package:

  $ make_dune_project 3.26
  $ echo '(package (name main) (allow_empty) (dir .))' >>dune-project
  $ rebuild
  3
  let source = "managed lexer"
  let source = "managed parser"
  managed toplevel
  true

An unscoped package sees them too:

  $ make_dune_project 3.26
  $ echo '(package (name main) (allow_empty))' >>dune-project
  $ rebuild
  3
  let source = "managed lexer"
  let source = "managed parser"
  managed toplevel
  true

Mounted projects use the same selected compiler, even when they only depend on
the metadata package rather than the package installing its tools.

  $ mkdir _native
  $ cp dune lexer.mll parser.mly _native/
  $ (cd _native && make_dune_project_with_package 3.25 native)
  $ echo '(library (public_name native))' >>_native/dune
  $ make_lockpkg native <<EOF
  > (version 1)
  > (depends mycaml)
  > (source (copy $PWD/_native))
  > (build (run false))
  > EOF
  $ native_dir=_build/default/.pkg/native
  $ dune build "$native_dir/lexer.ml" "$native_dir/parser.ml" \
  >   "$native_dir/toplevel-output" "$native_dir/private-available"
  $ cat "$native_dir/lexer.ml" "$native_dir/parser.ml" \
  >   "$native_dir/toplevel-output" "$native_dir/private-available"
  let source = "managed lexer"
  let source = "managed parser"
  managed toplevel
  true

The locked compiler is asked for its configuration once per build,
however many of its tools are looked up and from however many packages.

  $ dune build lexer.ml parser.ml toplevel-output \
  >   "$native_dir/lexer.ml" "$native_dir/parser.ml" "$native_dir/toplevel-output"
  $ dune trace cat | grep -c '"name":"start".*"-config"'
  1
