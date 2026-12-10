The sys-ocaml-version variable reports the version of the OCaml compiler found
in the PATH. This doesn't need opam: we compare dune's answer with the output
of ocaml -vnum.

DUNE_CONFIG__SYS_OCAML_VERSION is usually set to keep tests consistent across
platforms, so unset it to expose the real compiler to dune.

  $ unset DUNE_CONFIG__SYS_OCAML_VERSION

  $ mkrepo
  $ mkpkg testpkg <<EOF
  > build: [
  >   ["echo" sys-ocaml-version]
  > ]
  > EOF
  $ solve testpkg
  Solution for dune.lock:
  - testpkg.0.0.1

  $ ocaml_version="$(ocaml -vnum)"
  $ ocaml_version_re=$(printf '%s' "$ocaml_version" | sed -e 's/[+]/\\&/g')
  $ build_pkg testpkg 2>&1 | dune_cmd subst "$ocaml_version_re" 'OCAML_VERSION'
  OCAML_VERSION
