Demonstrate ocaml/dune#10294: package build environment variables are not
relocated into the sandbox.

Dependency path variables (PATH, OCAMLPATH, OCAMLTOP_INCLUDE_PATH, MANPATH,
CAML_LD_LIBRARY_PATH, OCAMLFIND_IGNORE_DUPS_IN) point to
_build/_private/default/.pkg/dep/target/... outside .sandbox/, even though
dep is staged inside the sandbox.

OPAM_SWITCH_PREFIX points to the current package's own target directory
outside .sandbox/, rather than the sandboxed target directory being populated
during the build/install action.

  $ make_lockdir

  $ make_lockpkg dep <<'EOF'
  > (version 0.0.1)
  > (install
  >  (progn
  >   (run mkdir -p %{pkg-self:bin})
  >   (system "echo dep-ok > %{pkg-self:bin}/dep-marker")))
  > EOF

  $ make_lockpkg consumer <<'EOF'
  > (version 0.0.1)
  > (depends dep)
  > (build
  >  (system
  >   "\> echo "PWD=$PWD"
  >   "\> if [ -e ../../dep/target ]; then echo "dep-in-sandbox=yes"; else echo "dep-in-sandbox=no"; fi
  >   "\> show_dep_entry() {
  >   "\>   entry=$(printf '%s\n' "$2" | tr ':;' '\n' | grep '\.pkg/dep/' | head -n 1)
  >   "\>   echo "$1=$entry"
  >   "\> }
  >   "\> show_dep_entry PATH "$PATH"
  >   "\> show_dep_entry OCAMLPATH "$OCAMLPATH"
  >   "\> show_dep_entry OCAMLTOP_INCLUDE_PATH "$OCAMLTOP_INCLUDE_PATH"
  >   "\> show_dep_entry MANPATH "$MANPATH"
  >   "\> show_dep_entry CAML_LD_LIBRARY_PATH "$CAML_LD_LIBRARY_PATH"
  >   "\> show_dep_entry OCAMLFIND_IGNORE_DUPS_IN "$OCAMLFIND_IGNORE_DUPS_IN"
  >   "\> echo "OPAM_SWITCH_PREFIX=$OPAM_SWITCH_PREFIX"
  >  ))
  > (install
  >  (progn
  >   (run mkdir -p %{pkg-self:bin})
  >   (system "echo via-pform > %{pkg-self:bin}/via-pform")
  >   (system
  >    "\> if [ -e "$OPAM_SWITCH_PREFIX/bin/via-pform" ]; then
  >    "\>   echo "prefix-matches-sandbox-target=yes"
  >    "\> else
  >    "\>   echo "prefix-matches-sandbox-target=no"
  >    "\> fi
  >   )))
  > EOF

  $ build_pkg consumer 2>&1 | censor
  PWD=$PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/consumer/source
  dep-in-sandbox=yes
  PATH=$PWD/_build/_private/default/.pkg/dep/target/bin
  OCAMLPATH=$PWD/_build/_private/default/.pkg/dep/target/lib
  OCAMLTOP_INCLUDE_PATH=$PWD/_build/_private/default/.pkg/dep/target/lib/toplevel
  MANPATH=$PWD/_build/_private/default/.pkg/dep/target/man
  CAML_LD_LIBRARY_PATH=$PWD/_build/_private/default/.pkg/dep/target/lib/stublibs
  OCAMLFIND_IGNORE_DUPS_IN=$PWD/_build/_private/default/.pkg/dep/target/lib
  OPAM_SWITCH_PREFIX=$PWD/_build/_private/default/.pkg/consumer/target
  prefix-matches-sandbox-target=no
