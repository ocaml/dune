Packages disabled by enabled_if should not get @doc or @doc-new rules:

  $ cat > dune-project << EOF
  > (lang dune 3.22)
  > (using unreleased 0.1)
  > (package
  >  (name disabled_pkg)
  >  (enabled_if false))
  > (package
  >  (name enabled_pkg))
  > EOF

  $ mkdir -p disabled_lib enabled_lib
  $ cat > disabled_lib/dune << EOF
  > (library (public_name disabled_pkg))
  > EOF
  $ cat > disabled_lib/disabled_pkg.ml << EOF
  > let x = 1
  > EOF
  $ cat > enabled_lib/dune << EOF
  > (library (public_name enabled_pkg))
  > EOF
  $ cat > enabled_lib/enabled_pkg.ml << EOF
  > let y = 2
  > EOF

  $ dune build @doc
  Error: No rule found for alias _doc/_html/disabled_pkg/doc
  -> required by alias doc
  [1]
  $ ls _build/default/_doc/_html | sort
  enabled_pkg
  index.html
  odoc.support
  sherlodoc.js

  $ dune build @doc-new
  $ ls _build/default/_doc_new/html/docs/local | sort
  enabled_pkg
  index.html

When all packages in a project are disabled, @doc and @doc-new should build
nothing for them:

  $ rm -rf _build enabled_lib
  $ cat > dune-project << EOF
  > (lang dune 3.22)
  > (using unreleased 0.1)
  > (package
  >  (name disabled_pkg)
  >  (enabled_if false))
  > EOF

  $ dune build @doc
  Error: No rule found for alias _doc/_html/disabled_pkg/doc
  -> required by alias doc
  [1]
  $ test -d _build/default/_doc/_html/disabled_pkg && echo "exists" || echo "absent"
  absent
  $ dune build @doc-new
  File "page-docs.odoc":
  Warning: Failed to lookup child page dummy
  $ test -d _build/default/_doc_new && echo "exists" || echo "absent"
  exists
