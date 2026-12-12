A package is built natively iff the root project of its source declares it.
Dune files are not consulted: a package declared by its root project is native
even without any, and its recipe is skipped.

  $ make_dune_project 3.26
  $ make_lockdir
  $ mkdir _eligibility
  $ printf '(lang dune 3.25)\n(package (name probe))\n' > _eligibility/dune-project
  $ make_probe() {
  >   make_lockpkg "$1" <<EOF
  > (version 1.0)
  > (source (copy $PWD/$2))
  > (build (system "mkdir -p %{prefix}/share/$1; echo opaque > %{prefix}/share/$1/marker"))
  > EOF
  > }
  $ make_probe probe _eligibility
  $ dune build _build/default/.pkg/probe/_install/share/probe/marker; echo "exit: $?"
  Error: Don't know how to build
  _build/default/.pkg/probe/_install/share/probe/marker
  exit: 1

Adding an unrelated nested project does not change that choice.

  $ mkdir _eligibility/unrelated
  $ printf '(lang dune 3.25)\n(package (name unrelated))\n' > _eligibility/unrelated/dune-project
  $ echo '(rule (target output) (action (write-file %{target} unrelated)))' > _eligibility/unrelated/dune
  $ dune build _build/default/.pkg/probe/_install/share/probe/marker; echo "exit: $?"
  Error: Don't know how to build
  _build/default/.pkg/probe/_install/share/probe/marker
  exit: 1

Rules in a subdirectory of the root project are built natively.

  $ mkdir _eligibility/own
  $ echo '(rule (target output) (action (write-file %{target} native)))' > _eligibility/own/dune
  $ dune build _build/default/.pkg/probe/own/output
  $ cat _build/default/.pkg/probe/own/output
  native

A package whose root project declares it, plus an unrelated nested project
using a dune language version newer than this dune supports. On main the
nested project is never loaded and the recipe runs. Here the package is native,
so its build loads the nested project and fails.

  $ mkdir _rootowned
  $ printf '(lang dune 3.25)\n(package (name rootowned))\n' > _rootowned/dune-project
  $ mkdir _rootowned/vendored
  $ printf '(lang dune 99.0)\n' > _rootowned/vendored/dune-project
  $ make_probe rootowned _rootowned
  $ (dune build _build/default/.pkg/rootowned/_install/share/rootowned/marker
  >  echo "exit: $?") 2>&1 | grep -v '^- [0-9]'
  File "_build/default/.pkg/rootowned/vendored/dune-project", line 1, characters 11-15:
  Error: Version 99.0 of the dune language is not supported by this version of
  Dune.
  This version of Dune supports the following versions of the dune language:
  Hint: Upgrade Dune to a version that supports (lang dune 99.0).
  Hint: If this file is part of your project, you can instead lower the dune
  language version.
  exit: 1

A package declared only by a nested project is built by its recipe, even when
that project has rules.

  $ mkdir -p _nested/sub
  $ printf '(lang dune 3.25)\n' > _nested/dune-project
  $ printf '(lang dune 3.25)\n(package (name nested))\n' > _nested/sub/dune-project
  $ echo '(rule (target output) (action (write-file %{target} native)))' > _nested/sub/dune
  $ make_probe nested _nested
  $ dune build _build/default/.pkg/nested/_install/share/nested/marker
  $ cat _build/default/.pkg/nested/_install/share/nested/marker
  opaque

A package that its root project disables is built by its recipe.

  $ mkdir _disabled
  $ cat > _disabled/dune-project <<'EOF'
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (package (name disabled) (enabled_if false))
  > EOF
  $ echo '(rule (target output) (action (write-file %{target} native)))' > _disabled/dune
  $ make_probe disabled _disabled
  $ dune build _build/default/.pkg/disabled/_install/share/disabled/marker
  $ cat _build/default/.pkg/disabled/_install/share/disabled/marker
  opaque

The lock's compiler always runs its recipe, even when its root project declares
it. Tarballs of ocaml-variants have this shape: a root dune-project, a dune file
and ocaml-variants.opam.

  $ mkdir compiler
  $ cd compiler
  $ make_dune_project 3.26
  $ make_lockdir
  $ echo '(ocaml mycaml)' >> ${source_lock_dir}/lock.dune
  $ mkdir _mycaml
  $ printf '(lang dune 3.25)\n' > _mycaml/dune-project
  $ echo 'opam-version: "2.0"' > _mycaml/mycaml.opam
  $ echo '(rule (target output) (action (write-file %{target} native)))' > _mycaml/dune
  $ make_probe mycaml _mycaml
  $ dune build _build/default/.pkg/mycaml/_install/share/mycaml/marker
  $ cat _build/default/.pkg/mycaml/_install/share/mycaml/marker
  opaque
  $ dune build _build/default/.pkg/mycaml/output
  Error: Don't know how to build _build/default/.pkg/mycaml/output
  [1]
