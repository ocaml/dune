The files field of the documentation stanza can place pages in subdirectories.
A page installed as odoc-pages/<dir>/<name>.mld is compiled with the parent id
<pkg>/<dir>, as described by odoc's driver conventions.

  $ cat > dune-project <<EOF
  > (lang dune 3.18)
  > (package (name my_pkg) (allow_empty))
  > EOF

  $ mkdir -p doc/guide
  $ cat > doc/dune <<EOF
  > (documentation
  >  (package my_pkg)
  >  (mld_files)
  >  (files
  >   index.mld
  >   (guide/index.mld as guide/index.mld)
  >   (guide/intro.mld as guide/intro.mld)
  >   (draft.mld as guide/advanced.mld)
  >   (tuto.mld as tutorial/first.mld)))
  > EOF
  $ cat > doc/index.mld <<EOF
  > {0 Root}
  > 
  > Path reference: {!/my_pkg/guide/intro}.
  > 
  > Current package reference: {!//tutorial/first}.
  > EOF
  $ cat > doc/guide/index.mld <<EOF
  > {0 Guide}
  > EOF
  $ cat > doc/guide/intro.mld <<EOF
  > {0 Intro}
  > 
  > See {!//guide/advanced}.
  > EOF
  $ cat > doc/draft.mld <<EOF
  > {0 Advanced}
  > EOF
  $ cat > doc/tuto.mld <<EOF
  > {0 First steps}
  > EOF

Two pages named index.mld in different directories are not duplicates:

  $ dune build @doc

The odoc files of pages are placed under their parent id:

  $ find _build/default/_doc/_odoc_pages/my_pkg -name '*.odoc' | sort
  _build/default/_doc/_odoc_pages/my_pkg/guide/page-advanced.odoc
  _build/default/_doc/_odoc_pages/my_pkg/guide/page-index.odoc
  _build/default/_doc/_odoc_pages/my_pkg/guide/page-intro.odoc
  _build/default/_doc/_odoc_pages/my_pkg/page-index.odoc
  _build/default/_doc/_odoc_pages/my_pkg/tutorial/page-first.odoc

Each page is rendered in its directory:

  $ find _build/default/_doc/_html/my_pkg -name '*.html' | sort
  _build/default/_doc/_html/my_pkg/guide/advanced.html
  _build/default/_doc/_html/my_pkg/guide/index.html
  _build/default/_doc/_html/my_pkg/guide/intro.html
  _build/default/_doc/_html/my_pkg/index.html
  _build/default/_doc/_html/my_pkg/tutorial/first.html

References to pages in subdirectories resolve:

  $ grep -o '<p>.*</p>' \
  >   _build/default/_doc/_html/my_pkg/index.html \
  >   _build/default/_doc/_html/my_pkg/guide/intro.html
  _build/default/_doc/_html/my_pkg/index.html:<p>Path reference: <a href="guide/intro.html"><code>intro</code></a>.</p><p>Current package reference: <a href="tutorial/first.html"><code>first</code></a>.</p>
  _build/default/_doc/_html/my_pkg/guide/intro.html:<p>See <a href="advanced.html"><code>advanced</code></a>.</p>

The sidebar reflects the hierarchy. The tutorial directory has no index page:

  $ grep -o '<nav class="odoc-toc odoc-global-toc">.*</nav>' \
  >   _build/default/_doc/_html/my_pkg/index.html
  <nav class="odoc-toc odoc-global-toc"><ul><li><a href="#" class="current_unit">Root</a><ul><li><a href="guide/index.html">Guide</a></li><li>tutorial<ul><li><a href="tutorial/first.html">First steps</a></li></ul></li></ul></li></ul></nav>

A directory of pages named after a library of the package shares the library's
parent id, <pkg>/<lib>. Its pages sit next to the modules of the library, and
pages and modules reference each other:

  $ mkdir foo
  $ cat > foo/dune <<EOF
  > (library (public_name my_pkg.foo) (name foo))
  > EOF
  $ echo '(** See {!/my_pkg/my_pkg.foo/draft}. *) val x : int' > foo/foo.mli
  $ echo 'let x = 1' > foo/foo.ml
  $ cat > doc/index.mld <<EOF
  > {0 Root}
  > Page: {!/my_pkg/my_pkg.foo/draft}. Module: {!/my_pkg.foo/Foo}.
  > EOF
  $ cat > doc/dune <<EOF
  > (documentation
  >  (package my_pkg)
  >  (mld_files)
  >  (files index.mld (draft.mld as my_pkg.foo/draft.mld)))
  > EOF
  $ dune build @doc
  $ find _build/default/_doc/_html/my_pkg/my_pkg.foo -name '*.html' | sort
  _build/default/_doc/_html/my_pkg/my_pkg.foo/Foo/index.html
  _build/default/_doc/_html/my_pkg/my_pkg.foo/draft.html
  _build/default/_doc/_html/my_pkg/my_pkg.foo/index.html
  $ grep -o '<p>Page.*</p>' _build/default/_doc/_html/my_pkg/index.html
  <p>Page: <a href="my_pkg.foo/draft.html"><code>draft</code></a>. Module: <a href="my_pkg.foo/Foo/index.html"><code>Foo</code></a>.</p>
  $ grep -o '<p>See.*</p>' \
  >   _build/default/_doc/_html/my_pkg/my_pkg.foo/Foo/index.html
  <p>See <a href="../draft.html"><code>draft</code></a>.</p>
