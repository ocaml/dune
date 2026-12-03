Landing pages of the documentation. Following odoc's driver, each library of a
package has a landing page at <pkg>/<lib>/index listing its modules, and the
landing page of a package lists its pages and libraries.

  $ cat > dune-project <<EOF
  > (lang dune 3.18)
  > (package (name my_pkg))
  > EOF

  $ mkdir -p foo bar doc
  $ cat > foo/dune <<EOF
  > (library (public_name my_pkg.foo) (name foo))
  > EOF
  $ echo 'val x : int' > foo/foo.mli
  $ echo 'let x = 1' > foo/foo.ml
  $ cat > bar/dune <<EOF
  > (library (public_name my_pkg.bar) (name bar) (wrapped false))
  > EOF
  $ echo 'let a = 1' > bar/a.ml
  $ echo 'let b = 2' > bar/b.ml
  $ cat > doc/dune <<EOF
  > (documentation (package my_pkg) (mld_files guide))
  > EOF
  $ echo '{0 Guide}' > doc/guide.mld

  $ dune build @doc

  $ find _build/default/_doc/_html/my_pkg -name '*.html' | sort
  _build/default/_doc/_html/my_pkg/guide.html
  _build/default/_doc/_html/my_pkg/index.html
  _build/default/_doc/_html/my_pkg/my_pkg.bar/A/index.html
  _build/default/_doc/_html/my_pkg/my_pkg.bar/B/index.html
  _build/default/_doc/_html/my_pkg/my_pkg.bar/index.html
  _build/default/_doc/_html/my_pkg/my_pkg.foo/Foo/index.html
  _build/default/_doc/_html/my_pkg/my_pkg.foo/index.html
  _build/default/_doc/_html/my_pkg/src/index.html
  _build/default/_doc/_html/my_pkg/src/my_pkg.bar/a.ml.html
  _build/default/_doc/_html/my_pkg/src/my_pkg.bar/b.ml.html
  _build/default/_doc/_html/my_pkg/src/my_pkg.foo/foo.ml.html

The landing page of a library:

  $ grep -o '<a href="[^"]*"><code>[^<]*</code>' \
  >   _build/default/_doc/_html/my_pkg/my_pkg.bar/index.html
  <a href="A/index.html"><code>A</code>
  <a href="B/index.html"><code>B</code>

The landing page of the package:

  $ cat _build/default/_doc/_mlds/my_pkg/index.mld
  {0 my_pkg}
  
  
  
  {!/my_pkg/guide}
  {1 API}
  
  {2 Library my_pkg.bar}
  {!modules: A B}
  
  {2 Library my_pkg.foo}
  {!modules: Foo}
  
  

The sidebar:

  $ grep -o '<nav class="odoc-toc odoc-global-toc">.*</nav>' \
  >   _build/default/_doc/_html/my_pkg/index.html
  <nav class="odoc-toc odoc-global-toc"><ul><li><a href="#" class="current_unit">my_pkg</a><ul><li><a href="guide.html">Guide</a></li><li>Library <code>my_pkg.bar</code><ul><li><a href="my_pkg.bar/A/index.html">A</a></li><li><a href="my_pkg.bar/B/index.html">B</a></li></ul></li><li>Library <code>my_pkg.foo</code><ul><li><a href="my_pkg.foo/Foo/index.html">Foo</a></li></ul></li><li><a href="src/index.html">Sources</a></li></ul></li></ul></nav>

The landing page of the documentation:

  $ grep -o '<h[12][^>]*>.*</h[12]>\|<a href="[^"]*"[^>]*>[^<]*</a>' \
  >   _build/default/_doc/_html/index.html
  <h1 id="list-of-all-packages"><a href="#list-of-all-packages" class="anchor"></a>List of all packages</h1>
  <a href="my_pkg/index.html" title="index">my_pkg</a>

A page installed at the path of the landing page of a library:

  $ cat > doc/dune <<EOF
  > (documentation
  >  (package my_pkg)
  >  (mld_files)
  >  (files guide.mld (foo.mld as my_pkg.foo/index.mld)))
  > EOF
  $ echo '{0 Custom foo}' > doc/foo.mld
  $ dune build @doc
  $ grep -o '<h1[^>]*>.*</h1>' _build/default/_doc/_html/my_pkg/my_pkg.foo/index.html
  <h1 id="custom-foo"><a href="#custom-foo" class="anchor"></a>Custom foo</h1>
