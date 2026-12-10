The source code of the libraries of a package. Following odoc's driver, the
implementation of a module of the library <pkg>.<lib> is rendered at
<pkg>/src/<pkg>.<lib>/<file>.ml, and the documentation of the module links to
it.

  $ cat > dune-project <<EOF
  > (lang dune 3.18)
  > (package (name my_pkg))
  > EOF

The library has an internal module, Util, which has no interface:

  $ mkdir foo
  $ cat > foo/dune <<EOF
  > (library (public_name my_pkg.foo) (name foo))
  > EOF
  $ cat > foo/foo.mli <<EOF
  > (** The answer. *)
  > val x : int
  > EOF
  $ echo 'let x = Util.double 21' > foo/foo.ml
  $ echo 'let double y = 2 * y' > foo/util.ml

  $ dune build @doc

  $ find _build/default/_doc/_html/my_pkg -type f -not -name '*.json' | sort
  _build/default/_doc/_html/my_pkg/db.js
  _build/default/_doc/_html/my_pkg/index.html
  _build/default/_doc/_html/my_pkg/my_pkg.foo/Foo/index.html
  _build/default/_doc/_html/my_pkg/my_pkg.foo/index.html
  _build/default/_doc/_html/my_pkg/src/index.html
  _build/default/_doc/_html/my_pkg/src/my_pkg.foo/foo.ml.html
  _build/default/_doc/_html/my_pkg/src/my_pkg.foo/util.ml.html

The documentation of the module links to its source:

  $ grep -o '<a href="[^"]*" class="source_link">Source</a>' \
  >   _build/default/_doc/_html/my_pkg/my_pkg.foo/Foo/index.html
  <a href="../../src/my_pkg.foo/foo.ml.html" class="source_link">Source</a>
  <a href="../../src/my_pkg.foo/foo.ml.html#val-x" class="source_link">Source</a>

The source of a module links to the source of the modules it uses:

  $ grep -o 'href="util.ml.html[^"]*"' \
  >   _build/default/_doc/_html/my_pkg/src/my_pkg.foo/foo.ml.html
  href="util.ml.html#val-double"

The sources in the JSON output:

  $ dune build @doc-json
  $ find _build/default/_doc/_html/my_pkg/src -name '*.json' | sort
  _build/default/_doc/_html/my_pkg/src/index.html.json
  _build/default/_doc/_html/my_pkg/src/my_pkg.foo/foo.ml.html.json
  _build/default/_doc/_html/my_pkg/src/my_pkg.foo/util.ml.html.json

Two modules of a library whose sources have the same name, in different
directories:

  $ mkdir -p bar/a bar/b
  $ cat > bar/dune <<EOF
  > (include_subdirs qualified)
  > (library (public_name my_pkg.bar) (name bar))
  > EOF
  $ echo 'let x = 1' > bar/a/x.ml
  $ echo 'let x = 2' > bar/b/x.ml
  $ dune build @doc
  $ find _build/default/_doc/_html/my_pkg/src/my_pkg.bar -name '*.html' | sort
  _build/default/_doc/_html/my_pkg/src/my_pkg.bar/a/x.ml.html
  _build/default/_doc/_html/my_pkg/src/my_pkg.bar/b/x.ml.html

The sources of the package have a landing page:

  $ grep -o '<h1[^>]*>.*</h1>\|<p>.*</p>' \
  >   _build/default/_doc/_html/my_pkg/src/index.html
  <h1 id="sources"><a href="#sources" class="anchor"></a>Sources</h1>
  <p>This contains the rendered source for <code>my_pkg</code>. Use the sidebar to navigate them.</p>

A page installed at the path of the landing page of the sources replaces it:

  $ mkdir doc
  $ cat > doc/dune <<EOF
  > (documentation
  >  (package my_pkg)
  >  (mld_files)
  >  (files (sources.mld as src/index.mld)))
  > EOF
  $ echo '{0 Custom sources}' > doc/sources.mld
  $ dune build @doc
  $ grep -o '<h1[^>]*>.*</h1>' _build/default/_doc/_html/my_pkg/src/index.html
  <h1 id="custom-sources"><a href="#custom-sources" class="anchor"></a>Custom sources</h1>

An asset conflicting with the source of a module:

  $ echo '<p>Foo</p>' > doc/foo.html
  $ cat > doc/dune <<EOF
  > (documentation
  >  (package my_pkg)
  >  (mld_files)
  >  (files (foo.html as src/my_pkg.foo/foo.ml.html)))
  > EOF
  $ dune build @doc
  Error: Package my_pkg has an asset src/my_pkg.foo/foo.ml.html that conflicts
  with the rendered source of foo/foo.ml.
  -> required by alias doc
  [1]
