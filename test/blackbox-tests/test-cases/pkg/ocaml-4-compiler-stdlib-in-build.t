A locked OCaml 4.x compiler installs its standard library inside the
package's target directory in _build. Creating the findlib database checks
for files in the standard library (bigarray.cma, graphics.cma, nums.cma) to
decide on pre-OCaml 5 builtin libraries.

Our fake compiler wraps the real ocamlc, reporting version 4.14.1 and a
standard library inside its own target directory:

  $ mkdir mycamlsources
  $ touch mycamlsources/Makefile.config mycamlsources/bigarray.cma
  $ cat >mycamlsources/ocamlc <<EOF
  > #!/usr/bin/env sh
  > stdlib=\$(cd "\$(dirname "\$0")/../lib/ocaml" && pwd)
  > $(command -v ocamlc) -config | sed \
  >   -e 's|^version:.*|version: 4.14.1|' \
  >   -e "s|^standard_library:.*|standard_library: \$stdlib|"
  > EOF
  $ chmod +x mycamlsources/ocamlc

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
  >          "\| lib_root: [ "Makefile.config" { "ocaml/Makefile.config" }
  >          "\|             "bigarray.cma" { "ocaml/bigarray.cma" } ]
  >          "\| EOF
  > ))
  > EOF

  $ make_dune_project 3.25
  $ cat >dune <<EOF
  > (dirs :standard \ mycamlsources)
  > (rule
  >  (alias foo)
  >  (action (echo "ok\n")))
  > EOF

  $ dune build @foo 2>&1 | censor | head -n 8
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("as_outside_build_dir_exn",
     { path =
         In_build_dir
           "_private/default/.pkg/mycaml.0.0.1-$DIGEST/target/lib/ocaml/bigarray.cma"
  [1]

  $ dune installed-libraries 2>&1 | censor | grep -E 'bigarray|graphics|num'
           "_private/default/.pkg/mycaml.0.0.1-$DIGEST/target/lib/ocaml/bigarray.cma"
  [1]
