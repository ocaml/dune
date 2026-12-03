This test generates documentation for non-hidden modules only for a library:

  $ dune build @doc

 Hidden modules should be compiled
  $ find _build/default -name '*.odoc' | sort -n
  _build/default/_doc/_odoc/foo/foo/foo.odoc
  _build/default/_doc/_odoc/foo/foo/foo__.odoc
  _build/default/_doc/_odoc/foo/foo/foo__Bar.odoc
  _build/default/_doc/_odoc/foo/foo/impl-foo.odoc
  _build/default/_doc/_odoc/foo/foo/impl-foo__.odoc
  _build/default/_doc/_odoc/foo/foo/impl-foo__Bar.odoc
  _build/default/_doc/_odoc/foo/foo/page-index.odoc
  _build/default/_doc/_odoc_pages/foo/page-index.odoc
  _build/default/_doc/_odoc_pages/foo/src/page-index.odoc
  _build/default/_doc/_odoc_pages/page-index.odoc

 Hidden modules should not be linked
  $ find _build/default -name '*.odocl' | sort -n
  _build/default/_doc/_odocls/foo/foo/foo.odocl
  _build/default/_doc/_odocls/foo/foo/impl-foo.odocl
  _build/default/_doc/_odocls/foo/foo/impl-foo__Bar.odocl
  _build/default/_doc/_odocls/foo/foo/page-index.odocl
  _build/default/_doc/_odocls/foo/page-index.odocl
  _build/default/_doc/_odocls/foo/src/page-index.odocl
  _build/default/_doc/_odocls/page-index.odocl

 We don't expect html for hidden modules
  $ find _build/default -name '*.html' | sort -n
  _build/default/_doc/_html/foo/foo/Foo/index.html
  _build/default/_doc/_html/foo/foo/index.html
  _build/default/_doc/_html/foo/index.html
  _build/default/_doc/_html/foo/src/foo/bar.ml.html
  _build/default/_doc/_html/foo/src/foo/foo.ml.html
  _build/default/_doc/_html/foo/src/index.html
  _build/default/_doc/_html/index.html
