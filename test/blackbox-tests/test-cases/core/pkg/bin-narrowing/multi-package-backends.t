Per-owner binary visibility, as in [multi-package.t], is independent of the
provider's backend. On top of that test, this one builds each tool from a Dune
source, natively and through an opaque recipe, and checks that:
- each owner can also run its tool, through [%{bin:...}] and by bare name;
- lookups use the installed name, not the source basename;
- a mounted requester is narrowed by its lock metadata, like a workspace one;
- an owner with no dependencies can neither discover nor run either tool;
- looking up one tool does not build the other, with either backend.

Create two distinct tools with renamed installation entries and shared
requester rules.

  $ (set -eu
  >  for owner in a b; do
  >    source="_providers/tool-$owner"
  >    mkdir -p "$source" "native/$owner"
  >    (cd "$source" && make_dune_project_with_package 3.25 "tool-$owner")
  >    printf '(install (section bin) (files (tool-%s.sh as bin-%s)))\n' \
  >      "$owner" "$owner" > "$source/dune"
  >    printf '#!/bin/sh\necho from-%s\n' "$owner" > "$source/tool-$owner.sh"
  >    chmod +x "$source/tool-$owner.sh"
  >    cat > "native/$owner/dune" <<EOF
  > (rule
  >  (target available)
  >  (action
  >   (with-stdout-to %{target}
  >    (echo %{bin-available:bin-a} %{bin-available:bin-b}))))
  > (rule
  >  (target pform-output)
  >  (action (with-stdout-to %{target} (run %{bin:bin-$owner}))))
  > (rule
  >  (target literal-output)
  >  (action (with-stdout-to %{target} (run bin-$owner))))
  > EOF
  >  done
  > )
  $ cp -R native/a native/denied
  $ cat > native/dune-project <<'EOF'
  > (lang dune 3.26)
  > (package (name pkg-a) (allow_empty) (dir a) (depends tool-a))
  > (package (name pkg-b) (allow_empty) (dir b) (depends tool-b))
  > (package (name denied) (allow_empty) (dir denied))
  > EOF
  $ cp -R native _mounted
  $ sed -i.bak 's/(name \(pkg-\)*/(name mounted-/' _mounted/dune-project

The mounted requesters are always native. Only the tool providers vary:

  $ mounted="$PWD/_mounted"
  $ cd native
  $ make_dune_source_lockpkg native mounted-a "$mounted"
  $ echo '(depends tool-a)' >> dune.lock/mounted-a.pkg
  $ make_dune_source_lockpkg native mounted-b "$mounted"
  $ echo '(depends tool-b)' >> dune.lock/mounted-b.pkg
  $ make_dune_source_lockpkg native mounted-denied "$mounted"
  $ cd ..
  $ cp -R native opaque
  $ make_backend_lockdirs tool-a "$PWD/_providers/tool-a"
  $ make_backend_lockdirs tool-b "$PWD/_providers/tool-b"

Each owner check builds the three outputs of one requester directory and
prints them. A denied owner builds each output separately, so the pform and
literal lookups fail on their own.

  $ show_owner() (
  >   cd "$1"
  >   dune build "$2"/{available,pform-output,literal-output}
  >   echo "$(cat "$2/available")"
  >   cat "$2"/{pform-output,literal-output}
  > )
  $ show_denied() (
  >   cd "$1"
  >   dune build "$2/available"
  >   echo "$(cat "$2/available")"
  >   dune build "$2/pform-output"
  >   dune build "$2/literal-output"
  > )

First build only owner a. Looking up its declared tool must not materialise
the unrelated tool: inspect the native artifact, not its unused install prefix.

  $ show_owner native _build/default/a
  true false
  from-a
  from-a
  $ test -f native/_build/default/.pkg/tool-a/tool-a.sh
  $ test ! -e native/_build/default/.pkg/tool-b/tool-b.sh

The opaque case has the same cold lookup, but cookie existence is the
load-bearing build check for this backend.

  $ show_owner opaque _build/default/a
  true false
  from-a
  from-a
  $ test ! -e opaque/_build/default/.pkg/tool-b/_install/cookie

The reciprocal owner sees b, not a. Both providers are now built, so later
denials cannot pass just because their program has not been built yet.

  $ show_owner native _build/default/b
  false true
  from-b
  from-b
  $ show_owner opaque _build/default/b
  false true
  from-b
  from-b
  $ cat opaque/_build/default/.pkg/tool-{a,b}/_install/opaque-recipe
  opaque
  opaque

Mounted requesters use their lock metadata, not the workspace owner's
dependencies. Both reciprocal owners must still resolve their own tool.

  $ mounted_a=$pkg_root/mounted-a/a
  $ mounted_b=$pkg_root/mounted-b/b
  $ mounted_denied=$pkg_root/mounted-denied/denied
  $ show_owner native $mounted_a
  true false
  from-a
  from-a
  $ show_owner native $mounted_b
  false true
  from-b
  from-b
  $ show_owner opaque $mounted_a
  true false
  from-a
  from-a
  $ show_owner opaque $mounted_b
  false true
  from-b
  from-b

An empty-dependency owner cannot discover or run either warmed provider.
Keep the failing pform and literal lookups separate, including the logical
mounted paths in their diagnostics.

The denial is decided before any provider is consulted, so the backend cannot
matter and only the native lock directory is checked.

  $ show_denied native _build/default/denied
  false false
  File "denied/dune", line 8, characters 40-52:
  8 |  (action (with-stdout-to %{target} (run %{bin:bin-a}))))
                                              ^^^^^^^^^^^^
  Error: Program bin-a not found in the tree or in PATH
   (context: default)
  Hint: add a dependency on the package installing "bin-a" to this package
  File "denied/dune", line 11, characters 40-45:
  11 |  (action (with-stdout-to %{target} (run bin-a))))
                                               ^^^^^
  Error: Program bin-a not found in the tree or in PATH
   (context: default)
  Hint: add a dependency on the package installing "bin-a" to this package
  [1]
  $ show_denied native $mounted_denied
  false false
  File "_build/default/.pkg/mounted-denied/denied/dune", line 8, characters 40-52:
  Error: Program bin-a not found in the tree or in PATH
   (context: default)
  Hint: add a dependency on the package installing "bin-a" to this package
  File "_build/default/.pkg/mounted-denied/denied/dune", line 11, characters 40-45:
  Error: Program bin-a not found in the tree or in PATH
   (context: default)
  Hint: add a dependency on the package installing "bin-a" to this package
  [1]
