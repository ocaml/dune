This test generates documentation using odoc for a library:

  $ cp ../simple-project/* .
  $ dune build @doc

This test if `.odocl` files are generated
  $ find _build/default/_doc/_odocls -name '*.odocl' | sort -n
  _build/default/_doc/_odocls/bar/bar/bar.odocl
  _build/default/_doc/_odocls/bar/bar/impl-bar.odocl
  _build/default/_doc/_odocls/bar/bar/page-index.odocl
  _build/default/_doc/_odocls/bar/page-index.odocl
  _build/default/_doc/_odocls/bar/src/page-index.odocl
  _build/default/_doc/_odocls/foo/foo.byte/foo_byte.odocl
  _build/default/_doc/_odocls/foo/foo.byte/impl-foo_byte.odocl
  _build/default/_doc/_odocls/foo/foo.byte/page-index.odocl
  _build/default/_doc/_odocls/foo/foo/foo.odocl
  _build/default/_doc/_odocls/foo/foo/foo2.odocl
  _build/default/_doc/_odocls/foo/foo/impl-foo.odocl
  _build/default/_doc/_odocls/foo/foo/impl-foo2.odocl
  _build/default/_doc/_odocls/foo/foo/impl-foo3.odocl
  _build/default/_doc/_odocls/foo/foo/page-index.odocl
  _build/default/_doc/_odocls/foo/page-index.odocl
  _build/default/_doc/_odocls/foo/src/page-index.odocl
  _build/default/_doc/_odocls/page-index.odocl

  $ find . -name '*.js' | sort -n
  ./_build/default/_doc/_html/bar/db.js
  ./_build/default/_doc/_html/foo/db.js
  ./_build/default/_doc/_html/odoc.support/highlight.pack.js
  ./_build/default/_doc/_html/odoc.support/katex.min.js
  ./_build/default/_doc/_html/odoc.support/odoc_search.js
  ./_build/default/_doc/_html/sherlodoc.js
  $ cat ./_build/default/_doc/_html/bar/db.js
  /* Sherlodoc DB for: */
  /*   - ../../_odocls/bar/page-index.odocl */
  /*   - --favored ../../_odocls/bar/bar/bar.odocl */
  /*   - --favored ../../_odocls/bar/bar/page-index.odocl */
  /*   - --favored ../../_odocls/bar/src/page-index.odocl */
  $ cat ./_build/default/_doc/_html/foo/db.js
  /* Sherlodoc DB for: */
  /*   - ../../_odocls/foo/page-index.odocl */
  /*   - --favored ../../_odocls/foo/foo.byte/foo_byte.odocl */
  /*   - --favored ../../_odocls/foo/foo.byte/page-index.odocl */
  /*   - --favored ../../_odocls/foo/foo/foo2.odocl */
  /*   - --favored ../../_odocls/foo/foo/foo.odocl */
  /*   - --favored ../../_odocls/foo/foo/page-index.odocl */
  /*   - --favored ../../_odocls/foo/src/page-index.odocl */



  $ dune runtest
  <!DOCTYPE html>
  <html xmlns="http://www.w3.org/1999/xhtml"><head><title>index (index)</title><meta charset="utf-8"/><link rel="stylesheet" href="odoc.support/odoc.css"/><meta name="generator" content="odoc 3.2.1"/><meta name="viewport" content="width=device-width,initial-scale=1.0"/><script src="odoc.support/highlight.pack.js"></script><script>hljs.initHighlightingOnLoad();</script></head><body class="odoc"><nav class="odoc-nav"></nav><header class="odoc-preamble"><h1 id="list-of-all-packages"><a href="#list-of-all-packages" class="anchor"></a>List of all packages</h1><ul><li><a href="bar/index.html" title="index">bar</a></li><li><a href="foo/index.html" title="index">foo</a></li></ul></header><div class="odoc-content"></div></body></html>

  $ dune build @foo-mld
  {0 foo}
  
  
  {1 API}
  
  {2 Library foo}
  {!modules: Foo Foo2}
  
  {2 Library foo.byte}
  {!modules: Foo_byte}
  
  

  $ dune build @bar-mld
  {0 bar}
  
  
  {1 API}
  
  {2 Library bar}
  {!modules: Bar}
  
  
