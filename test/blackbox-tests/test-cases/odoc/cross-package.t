References from a package to the pages and assets of another package of the
workspace. Following odoc's driver conventions, the page trees a package may
reference are its dependencies marked with :with-doc, which dune also lists in
the odoc-config.sexp file it installs.

  $ cat > dune-project <<EOF
  > (lang dune 3.18)
  > (package (name a) (depends (b :with-doc)))
  > (package (name b) (depends (a :with-doc)))
  > (package (name c) (depends a))
  > EOF

Package a has pages, including one in a subdirectory, an asset and a library.
It references package b, which references it back:

  $ mkdir -p a/doc/guide a/doc/img b/doc c/doc
  $ cat > a/dune <<EOF
  > (library (public_name a.lib) (name alib))
  > EOF
  $ echo 'val x : int' > a/alib.mli
  $ echo 'let x = 1' > a/alib.ml
  $ cat > a/doc/dune <<EOF
  > (documentation
  >  (package a)
  >  (mld_files)
  >  (files
  >   index.mld
  >   (guide/intro.mld as guide/intro.mld)
  >   (img/logo.png as img/logo.png)))
  > EOF
  $ cat > a/doc/index.mld <<EOF
  > {0 Package a}
  > 
  > Back reference: {!/b/index}.
  > EOF
  $ echo '{0 Introduction to a}' > a/doc/guide/intro.mld
  $ echo 'logo' > a/doc/img/logo.png

Package b references the pages and the asset of a, from a page and from a
module:

  $ cat > b/dune <<EOF
  > (library (public_name b.lib) (name blib) (libraries a.lib))
  > EOF
  $ cat > b/blib.mli <<EOF
  > (** See {!/a/guide/intro}. *)
  > val y : int
  > EOF
  $ echo 'let y = Alib.x' > b/blib.ml
  $ cat > b/doc/dune <<EOF
  > (documentation (package b) (mld_files index))
  > EOF
  $ cat > b/doc/index.mld <<EOF
  > {0 Package b}
  > 
  > Page: {!/a/index}.
  > 
  > Page in a subdirectory: {!/a/guide/intro}.
  > 
  > Asset: {image!/a/img/logo.png}
  > EOF

Package c depends on a without :with-doc:

  $ cat > c/doc/dune <<EOF
  > (documentation (package c) (mld_files index))
  > EOF
  $ cat > c/doc/index.mld <<EOF
  > {0 Package c}
  > 
  > Page: {!/a/index}.
  > EOF

  $ dune build @doc
  File "../../../c/doc/index.mld", line 3, characters 6-17:
  Warning: Failed to resolve reference /a/index Path '/a/index' not found
  File "../../../a/doc/index.mld", line 3, characters 16-27:
  Warning: Failed to resolve reference /b/index Path '/b/index' not found
  File "../../../b/doc/index.mld", line 7, characters 7-30:
  Warning: Failed to resolve reference /a/img/logo.png Path '/a/img/logo.png' not found
  File "../../../b/doc/index.mld", line 5, characters 24-41:
  Warning: Failed to resolve reference /a/guide/intro Path '/a/guide/intro' not found
  File "../../../b/doc/index.mld", line 3, characters 6-17:
  Warning: Failed to resolve reference /a/index Path '/a/index' not found
  File "b/blib.mli", line 1, characters 8-25:
  Warning: Failed to resolve reference /a/guide/intro Path '/a/guide/intro' not found

References from b to a:

  $ grep -o '<p>.*</p>' _build/default/_doc/_html/b/index.html
  <p>Page: <code>/a/index</code>.</p><p>Page in a subdirectory: <code>/a/guide/intro</code>.</p><p>Asset: </p>
  $ grep -o '<img [^>]*>' _build/default/_doc/_html/b/index.html
  [1]
  $ grep -o '<p>See.*</p>' _build/default/_doc/_html/b/b.lib/Blib/index.html
  <p>See <code>/a/guide/intro</code>.</p>

References from a back to b:

  $ grep -o '<p>Back.*</p>' _build/default/_doc/_html/a/index.html
  <p>Back reference: <code>/b/index</code>.</p>

References from c to a, which is not a :with-doc dependency of c:

  $ grep -o '<p>.*</p>' _build/default/_doc/_html/c/index.html
  <p>Page: <code>/a/index</code>.</p>

Package a declares itself as a :with-doc dependency, b declares a twice, and c
declares a :with-doc dependency on a package outside of the workspace, whose
documentation is not built:

  $ cat > dune-project <<EOF
  > (lang dune 3.22)
  > (warnings (duplicate_deps disabled))
  > (package (name a) (depends (a :with-doc) (b :with-doc)))
  > (package (name b) (depends (a :with-doc) (a (and :with-doc (>= 1.0)))))
  > (package (name c) (depends (a :with-doc) (ext :with-doc)))
  > EOF
  $ dune build @doc
  $ grep -o '<p>.*</p>' _build/default/_doc/_html/c/index.html
  <p>Page: <code>/a/index</code>.</p>
