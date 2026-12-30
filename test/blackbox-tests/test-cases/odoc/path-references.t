odoc 3 path references name a page or module by the tree it belongs to:
{!/pkg/page} for a page of package [pkg], {!/lib/Module} for a module of
library [lib]. odoc resolves them at link time from the page trees (-P) and
module trees (-L), which dune does not pass yet.

  $ cat > dune-project <<EOF
  > (lang dune 3.0)
  > (package (name my_pkg))
  > EOF

  $ mkdir foo bar baz priv
  $ cat > foo/dune <<EOF
  > (library (public_name my_pkg.foo) (name foo))
  > EOF
  $ cat > foo/foo.mli <<EOF
  > val x : int
  > EOF
  $ cat > foo/foo.ml <<EOF
  > let x = 1
  > EOF

  $ cat > bar/dune <<EOF
  > (library (public_name my_pkg.bar) (name bar) (libraries my_pkg.foo))
  > EOF
  $ cat > bar/bar.mli <<EOF
  > (** Flat reference: {!Foo.x}.
  > 
  >     Module path reference: {!/my_pkg.foo/Foo.x}.
  > 
  >     Page path reference: {!/my_pkg/guide}.
  > 
  >     Current package reference: {!//guide}.
  > 
  >     Reference to a library that is not a dependency: {!/my_pkg.baz/Baz.z}. *)
  > val y : int
  > EOF
  $ cat > bar/bar.ml <<EOF
  > let y = Foo.x
  > EOF

A library of the package that bar does not depend on:

  $ cat > baz/dune <<EOF
  > (library (public_name my_pkg.baz) (name baz))
  > EOF
  $ cat > baz/baz.mli <<EOF
  > val z : int
  > EOF
  $ cat > baz/baz.ml <<EOF
  > let z = 2
  > EOF

A private library of the package:

  $ cat > priv/dune <<EOF
  > (library (name priv) (package my_pkg))
  > EOF
  $ cat > priv/priv.mli <<EOF
  > val p : int
  > EOF
  $ cat > priv/priv.ml <<EOF
  > let p = 3
  > EOF

  $ cat > dune <<EOF
  > (documentation (package my_pkg))
  > EOF
  $ cat > index.mld <<EOF
  > {0 my_pkg}
  > 
  > Flat page reference: {!page-guide}.
  > 
  > Page path reference: {!/my_pkg/guide}.
  > 
  > Module path reference: {!/my_pkg.bar/Bar}.
  > 
  > Private library reference: {!/priv/Priv}.
  > EOF
  $ cat > guide.mld <<EOF
  > {0 Guide}
  > EOF

Path references do not resolve (sorted, as the pages are linked in parallel):

  $ dune build @doc 2>&1 | grep 'Failed to resolve' | sort
  Warning: Failed to resolve reference //guide Path '//guide' not found
  Warning: Failed to resolve reference /my_pkg.bar/Bar Path '/my_pkg.bar/Bar' not found
  Warning: Failed to resolve reference /my_pkg.baz/Baz.z Path '/my_pkg.baz/Baz' not found
  Warning: Failed to resolve reference /my_pkg.foo/Foo.x Path '/my_pkg.foo/Foo' not found
  Warning: Failed to resolve reference /my_pkg/guide Path '/my_pkg/guide' not found
  Warning: Failed to resolve reference /my_pkg/guide Path '/my_pkg/guide' not found
  Warning: Failed to resolve reference /priv/Priv Path '/priv/Priv' not found

Only flat references are rendered as links:

  $ grep -o '<p>.*</p>' \
  >   _build/default/_doc/_html/my_pkg/Bar/index.html \
  >   _build/default/_doc/_html/my_pkg/index.html
  _build/default/_doc/_html/my_pkg/Bar/index.html:<p>Flat reference: <a href="../Foo/index.html#val-x"><code>Foo.x</code></a>.</p><p>Module path reference: <code>/my_pkg.foo/Foo.x</code>.</p><p>Page path reference: <code>/my_pkg/guide</code>.</p><p>Current package reference: <code>//guide</code>.</p><p>Reference to a library that is not a dependency: <code>/my_pkg.baz/Baz.z</code>.</p>
  _build/default/_doc/_html/my_pkg/index.html:<p>Flat page reference: <a href="guide.html"><code>guide</code></a>.</p><p>Page path reference: <code>/my_pkg/guide</code>.</p><p>Module path reference: <code>/my_pkg.bar/Bar</code>.</p><p>Private library reference: <code>/priv/Priv</code>.</p>

Path references to the dependencies of a private library without a package do
not resolve either:

  $ mkdir solo solo_dep
  $ cat > solo_dep/dune <<EOF
  > (library (name solo_dep))
  > EOF
  $ cat > solo_dep/solo_dep.mli <<EOF
  > val v : int
  > EOF
  $ cat > solo_dep/solo_dep.ml <<EOF
  > let v = 4
  > EOF
  $ cat > solo/dune <<EOF
  > (library (name solo) (libraries solo_dep))
  > EOF
  $ cat > solo/solo.mli <<EOF
  > (** Flat reference: {!Solo_dep.v}.
  > 
  >     Module path reference: {!/solo_dep/Solo_dep.v}. *)
  > val w : int
  > EOF
  $ cat > solo/solo.ml <<EOF
  > let w = Solo_dep.v
  > EOF

  $ dune build @doc-private
  File "solo/solo.mli", line 3, characters 27-50:
  Warning: Failed to resolve reference /solo_dep/Solo_dep.v Path '/solo_dep/Solo_dep' not found
  $ grep -o '<p>.*</p>' _build/default/_doc/_html/solo@*/Solo/index.html
  <p>Flat reference: <a href="../../solo_dep@e3b9de2fb703/Solo_dep/index.html#val-v"><code>Solo_dep.v</code></a>.</p><p>Module path reference: <code>/solo_dep/Solo_dep.v</code>.</p>
