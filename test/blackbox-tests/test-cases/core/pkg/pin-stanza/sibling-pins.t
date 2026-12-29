Two pinned projects can pin the same package. Unlike a pin at the root,
neither sibling takes precedence over the other.

  $ mkrepo
  $ add_mock_repo_if_needed
  $ mkdir _a _b _one _two
  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > (pin (url "file://$PWD/_a") (package (name a)))
  > (pin (url "file://$PWD/_b") (package (name b)))
  > (package (name main) (depends a b))
  > EOF
  $ for dir in _one _two; do
  >   printf '(lang dune 3.26)\n(package (name c))\n' > "$dir/dune-project"
  > done
  $ pin () {
  >   cat >"_$1/dune-project" <<EOF
  > (lang dune 3.26)
  > (pin (url "file://$PWD/_$2") (package (name c) (version $3)))
  > (package (name $1) (depends c))
  > EOF
  > }

Different sources conflict. Check which source the diagnostic attributes
to the first chain, independent of which sibling is visited first.

  $ pin a one 1
  $ pin b two 1
  $ dune pkg lock 2>err
  [1]
  $ grep '^Error:' err
  Error: package c is assigned more than once
  $ test ! -e dune.lock

The URL reported as already assigned belongs to the previous pin.

  $ awk '
  >   /already assigned/ { url = 1 }
  >   url && /_one|_two/ { first = /_one/ ? "a" : "b"; url = 0 }
  >   /for package [ab] in/ {
  >     if (first == $3) print (seen ? "incoming" : "previous")
  >     seen = 1
  >   }
  > ' err
  previous

An identical URL with a different version also conflicts.

  $ pin b one 2
  $ dune pkg lock 2>err
  [1]
  $ grep '^Error:' err
  Error: package c is assigned more than once
  $ test ! -e dune.lock

Identical assignments coalesce. Changing both versions updates the lock.

  $ pin b one 1
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - a.dev
  - b.dev
  - c.1
  $ pin a one 2
  $ pin b one 2
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - a.dev
  - b.dev
  - c.2
