Menhir type inference depends on the standard library. It used to depend on the
whole standard library directory in every case, which Dune digests recursively.

In an opam switch, `lib/ocaml` is shared with other packages (ocamlfind
installs `topfind` there), so a file disappearing from it during a parallel
opam install failed the build, and any change under it re-ran inference. (See
#17366).

The real failure is a race, so this test uses an entry that can never be
digested (a FIFO) to stand in for a file that disappears.

Install a wrapper compiler whose standard library is a copy we control, as in
relocatable-compiler-in-workspace.t:

  $ real_ocaml_bin=$(dirname "$(command -v ocamlc)")
  $ real_ocaml_lib=$(ocamlc -where)

  $ mkdir -p _opam/bin _opam/lib/ocaml
  $ {
  >   cat <<EOF
  > #!/bin/sh
  > real_ocaml_bin='$real_ocaml_bin'
  > EOF
  >   cat <<'EOF'
  > tool=$(basename "$0")
  > case "$tool" in
  > ocamlc | ocamlc.opt | ocamlopt | ocamlopt.opt)
  >   self_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
  >   OCAMLLIB="$self_dir/../lib/ocaml"
  >   export OCAMLLIB
  >   ;;
  > esac
  > exec "$real_ocaml_bin/$tool" "$@"
  > EOF
  > } > compiler
  $ chmod +x compiler
  $ for t in ocamlc ocamlc.opt ocamldep ocamldep.opt ocamlmklib ocamlobjinfo \
  >   ocamlopt ocamlopt.opt ocaml; do cp compiler _opam/bin/$t; done
  $ cp $real_ocaml_lib/*.cmi $real_ocaml_lib/Makefile.config _opam/lib/ocaml/
  $ export PATH=$PWD/_opam/bin:$PATH

  $ make_menhir_project 3.25 3.0
  $ cat > dune <<'EOF'
  > (library
  >  (name repro))
  > (menhir
  >  (modules parser))
  > EOF

  $ cat > parser.mly <<'EOF'
  > %token <int> INT
  > %token EOF
  > %start <int> main
  > %%
  > main:
  > | i = INT EOF { i + 1 }
  > EOF

  $ infer_runs() {
  >   dune trace cat | jq_dune -s '[.[] | progMatching("ocamlc") | select(.process_args | index("-i") != null) | .target_files] | length'
  > }

Baseline: inference runs once.

  $ dune build ./parser__mock.mli.inferred
  $ infer_runs
  1

A null build does not re-run it:

  $ dune build ./parser__mock.mli.inferred
  $ infer_runs
  0

Adding a file to the stdlib directory that is not an interface (what
installing `ocamlfind` does with `topfind`) does not re-run inference:

  $ touch _opam/lib/ocaml/topfind
  $ dune build ./parser__mock.mli.inferred
  $ infer_runs
  1

An entry in the stdlib directory that cannot be digested (standing in for a
file that disappears during the build) does not fail the build:

  $ mkfifo _opam/lib/ocaml/not-a-file
  $ dune build ./parser__mock.mli.inferred
  File "_unknown_", line 1, characters 0-0:
  Error: File unavailable:
  $TESTCASE_ROOT/_opam/bin/../lib/ocaml
  Unexpected file kind "S_DIR" (directory)
  [1]
  $ rm _opam/lib/ocaml/not-a-file

The stdlib's interfaces are still a dependency, so a switch update that
changes (simulated by adding an extra.cmi) them re-runs inference:

  $ cp _opam/lib/ocaml/stdlib.cmi _opam/lib/ocaml/extra.cmi
  $ dune build ./parser__mock.mli.inferred
  $ infer_runs
  1
