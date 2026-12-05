This test generates documentation using odoc for a library:

  $ cp ../simple-project/* .
  $ docs=_build/default/_doc_new/html/docs
  $ dune build \
  >   "$docs/db.js" \
  >   "$docs/odoc.support/highlight.pack.js" \
  >   "$docs/odoc.support/katex.min.js" \
  >   "$docs/odoc.support/odoc_search.js" \
  >   "$docs/sherlodoc.js"

We index the compiler directory (+ocaml), in which num is optionally present.
To make the test not depend on whether it is installed, we filter the output.

  $ scrub_num () {
  >   grep -v \
  >     -e arith_status.odocl \
  >     -e big_int.odocl \
  >     -e nat.odocl \
  >     -e num.odocl \
  >     -e ratio.odocl
  > }

This test if `.odocl` files are generated
  $ find . -name '*.odocl' | sort -n | scrub_num
  ./_build/default/_doc_new/index/local/bar/page-bar.odocl
  ./_build/default/_doc_new/index/local/foo/byte/page-byte.odocl
  ./_build/default/_doc_new/index/local/foo/page-foo.odocl
  ./_build/default/_doc_new/index/local/page-local.odocl
  ./_build/default/_doc_new/index/page-docs.odocl
  ./_build/default/_doc_new/index/stdlib/page-stdlib.odocl
  ./_build/default/_doc_new/odoc/local/bar/bar.odocl
  ./_build/default/_doc_new/odoc/local/foo/byte/foo_byte.odocl
  ./_build/default/_doc_new/odoc/local/foo/foo.odocl
  ./_build/default/_doc_new/odoc/local/foo/foo2.odocl
  ./_build/default/_doc_new/odoc/stdlib/camlinternalFormat.odocl
  ./_build/default/_doc_new/odoc/stdlib/camlinternalFormatBasics.odocl
  ./_build/default/_doc_new/odoc/stdlib/camlinternalLazy.odocl
  ./_build/default/_doc_new/odoc/stdlib/camlinternalMod.odocl
  ./_build/default/_doc_new/odoc/stdlib/camlinternalOO.odocl
  ./_build/default/_doc_new/odoc/stdlib/std_exit.odocl
  ./_build/default/_doc_new/odoc/stdlib/stdlib.odocl

This test if the sherlodoc js files are generated
  $ find . -name '*.js' | sort -n
  ./_build/default/_doc_new/html/docs/db.js
  ./_build/default/_doc_new/html/docs/odoc.support/highlight.pack.js
  ./_build/default/_doc_new/html/docs/odoc.support/katex.min.js
  ./_build/default/_doc_new/html/docs/odoc.support/odoc_search.js
  ./_build/default/_doc_new/html/docs/sherlodoc.js

  $ cat "$docs/db.js" | scrub_num
  /* Sherlodoc DB for: */
  /*   - ../../odoc/stdlib/camlinternalFormat.odocl */
  /*   - ../../odoc/stdlib/camlinternalFormatBasics.odocl */
  /*   - ../../odoc/stdlib/camlinternalLazy.odocl */
  /*   - ../../odoc/stdlib/camlinternalMod.odocl */
  /*   - ../../odoc/stdlib/camlinternalOO.odocl */
  /*   - ../../odoc/stdlib/std_exit.odocl */
  /*   - ../../odoc/stdlib/stdlib.odocl */
  /*   - --favored ../../index/page-docs.odocl */
  /*   - --favored ../../index/local/page-local.odocl */
  /*   - --favored ../../odoc/local/bar/bar.odocl */
  /*   - --favored ../../index/local/bar/page-bar.odocl */
  /*   - --favored ../../odoc/local/foo/foo2.odocl */
  /*   - --favored ../../odoc/local/foo/foo.odocl */
  /*   - --favored ../../index/local/foo/page-foo.odocl */
  /*   - --favored ../../odoc/local/foo/byte/foo_byte.odocl */
  /*   - --favored ../../index/local/foo/byte/page-byte.odocl */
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
  
  
