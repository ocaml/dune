The files field of the documentation stanza can install assets next to the
pages. An asset installed as odoc-pages/<dir>/<name> is compiled with the
parent id <pkg>/<dir>, as described by odoc's driver conventions, and pages and
modules can reference it.

  $ cat > dune-project <<EOF
  > (lang dune 3.18)
  > (package (name my_pkg) (allow_empty))
  > EOF

  $ mkdir -p doc/img foo
  $ cat > foo/dune <<EOF
  > (library (public_name my_pkg.foo) (name foo))
  > EOF
  $ cat > foo/foo.mli <<EOF
  > (** Logo: {image!/my_pkg/img/logo.png} *)
  > val x : int
  > EOF
  $ echo 'let x = 1' > foo/foo.ml

  $ cat > doc/dune <<EOF
  > (documentation
  >  (package my_pkg)
  >  (mld_files)
  >  (files
  >   index.mld
  >   banner.png
  >   (img/logo.png as img/logo.png)
  >   (schema.svg as my_pkg.foo/schema.svg)))
  > EOF
  $ cat > doc/index.mld <<EOF
  > {0 Root}
  > 
  > Banner: {image!banner.png}
  > 
  > Relative: {image!img/logo.png}
  > 
  > Absolute: {image!/my_pkg/img/logo.png}
  > 
  > Next to a library: {image!/my_pkg/my_pkg.foo/schema.svg}
  > EOF
  $ echo 'banner' > doc/banner.png
  $ echo 'logo' > doc/img/logo.png
  $ echo '<svg/>' > doc/schema.svg

  $ dune build @doc
  Warning: Dune does not yet support building documentation for assets.
  Ignoring banner.png, img/logo.png, my_pkg.foo/schema.svg.
  File "../../../doc/index.mld", line 9, characters 19-56:
  Warning: Failed to resolve reference /my_pkg/my_pkg.foo/schema.svg Path '/my_pkg/my_pkg.foo/schema.svg' not found
  File "../../../doc/index.mld", line 7, characters 10-38:
  Warning: Failed to resolve reference /my_pkg/img/logo.png Path '/my_pkg/img/logo.png' not found
  File "../../../doc/index.mld", line 5, characters 10-30:
  Warning: Failed to resolve reference ./img/logo.png Path 'img/logo.png' not found
  File "../../../doc/index.mld", line 3, characters 8-26:
  Warning: Failed to resolve reference ./banner.png Path 'banner.png' not found
  File "foo/foo.mli", line 1, characters 10-38:
  Warning: Failed to resolve reference /my_pkg/img/logo.png Path '/my_pkg/img/logo.png' not found

The assets in the HTML output:

  $ find _build/default/_doc/_html/my_pkg -type f -not -name '*.json' | sort
  _build/default/_doc/_html/my_pkg/db.js
  _build/default/_doc/_html/my_pkg/index.html
  _build/default/_doc/_html/my_pkg/my_pkg.foo/Foo/index.html

References to the assets, from a page and from a module:

  $ grep -o '<img [^>]*>' _build/default/_doc/_html/my_pkg/index.html
  [1]
  $ grep -o '<img [^>]*>' \
  >   _build/default/_doc/_html/my_pkg/my_pkg.foo/Foo/index.html
  [1]

The assets in the JSON output:

  $ dune build @doc-json
  Warning: Dune does not yet support building documentation for assets.
  Ignoring banner.png, img/logo.png, my_pkg.foo/schema.svg.
  $ find _build/default/_doc/_html/my_pkg -type f -not -name '*.json' | sort
  _build/default/_doc/_html/my_pkg/db.js
  _build/default/_doc/_html/my_pkg/index.html
  _build/default/_doc/_html/my_pkg/my_pkg.foo/Foo/index.html

Two assets installed at the same path in the documentation:

  $ echo 'other logo' > doc/other.png
  $ cat > doc/dune <<EOF
  > (documentation
  >  (package my_pkg)
  >  (mld_files)
  >  (files
  >   index.mld
  >   (img/logo.png as img/logo.png)
  >   (other.png as img/logo.png)))
  > EOF
  $ dune build @doc
  Warning: Dune does not yet support building documentation for assets.
  Ignoring img/logo.png, img/logo.png.

The HTML of an asset is generated where odoc resolves the references to it, so
an asset whose output would conflict with another file is rejected.

An asset conflicting with the HTML of a page:

  $ echo '<p>Intro</p>' > doc/intro.html
  $ echo '{0 Intro}' > doc/intro.mld
  $ cat > doc/dune <<EOF
  > (documentation
  >  (package my_pkg)
  >  (mld_files)
  >  (files index.mld intro.mld intro.html))
  > EOF
  $ dune build @doc
  Warning: Dune does not yet support building documentation for assets.
  Ignoring intro.html.
  File "../../../doc/index.mld", line 9, characters 19-56:
  Warning: Failed to resolve reference /my_pkg/my_pkg.foo/schema.svg Path '/my_pkg/my_pkg.foo/schema.svg' not found
  File "../../../doc/index.mld", line 7, characters 10-38:
  Warning: Failed to resolve reference /my_pkg/img/logo.png Path '/my_pkg/img/logo.png' not found
  File "../../../doc/index.mld", line 5, characters 10-30:
  Warning: Failed to resolve reference ./img/logo.png Path 'img/logo.png' not found
  File "../../../doc/index.mld", line 3, characters 8-26:
  Warning: Failed to resolve reference ./banner.png Path 'banner.png' not found
  File "foo/foo.mli", line 1, characters 10-38:
  Warning: Failed to resolve reference /my_pkg/img/logo.png Path '/my_pkg/img/logo.png' not found

An asset inside the HTML directory of a module:

  $ cat > doc/dune <<EOF
  > (documentation
  >  (package my_pkg)
  >  (mld_files)
  >  (files index.mld (img/logo.png as my_pkg.foo/Foo/logo.png)))
  > EOF
  $ dune build @doc
  Warning: Dune does not yet support building documentation for assets.
  Ignoring my_pkg.foo/Foo/logo.png.
  File "../../../doc/index.mld", line 9, characters 19-56:
  Warning: Failed to resolve reference /my_pkg/my_pkg.foo/schema.svg Path '/my_pkg/my_pkg.foo/schema.svg' not found
  File "../../../doc/index.mld", line 7, characters 10-38:
  Warning: Failed to resolve reference /my_pkg/img/logo.png Path '/my_pkg/img/logo.png' not found
  File "../../../doc/index.mld", line 5, characters 10-30:
  Warning: Failed to resolve reference ./img/logo.png Path 'img/logo.png' not found
  File "../../../doc/index.mld", line 3, characters 8-26:
  Warning: Failed to resolve reference ./banner.png Path 'banner.png' not found
  File "foo/foo.mli", line 1, characters 10-38:
  Warning: Failed to resolve reference /my_pkg/img/logo.png Path '/my_pkg/img/logo.png' not found

An asset conflicting with the search database:

  $ echo 'db' > doc/db.js
  $ cat > doc/dune <<EOF
  > (documentation
  >  (package my_pkg)
  >  (mld_files)
  >  (files index.mld db.js))
  > EOF
  $ dune build @doc
  Warning: Dune does not yet support building documentation for assets.
  Ignoring db.js.

The assets of a directory whose odoc warnings are fatal:

  $ echo '{0 Root}' > doc/index.mld
  $ cat > doc/dune <<EOF
  > (env (_ (odoc (warnings fatal))))
  > (documentation
  >  (package my_pkg)
  >  (mld_files)
  >  (files index.mld banner.png))
  > EOF
  $ dune build @doc
  Warning: Dune does not yet support building documentation for assets.
  Ignoring banner.png.
  File "foo/foo.mli", line 1, characters 10-38:
  Warning: Failed to resolve reference /my_pkg/img/logo.png Path '/my_pkg/img/logo.png' not found
  $ test -f _build/default/_doc/_html/my_pkg/banner.png
  [1]
