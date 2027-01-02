A plain path in (deps) declares a file dependency, even when it names an external
directory. Dune hashes that directory recursively without caching the recursive
digest by only the top-level directory's stat, so editing an existing child
invalidates the rule.

Contrast (source_tree inputs), which tracks child files and also detects the edit.

  $ export DUNE_TRACE=+cache
  $ mkdir -p external-inputs project/inputs
  $ echo original > external-inputs/input
  $ echo original > project/inputs/input
  $ external=$PWD/external-inputs
  $ cd project
  $ make_dune_project 3.26
  $ cat > dune <<EOF
  > (rule
  >  (target external.result)
  >  (deps "$external")
  >  (action
  >   (with-stdout-to external.result
  >    (run sh -c "cat '$external/input'"))))
  > (rule
  >  (target tree.result)
  >  (deps (source_tree inputs))
  >  (action
  >   (with-stdout-to tree.result
  >    (run sh -c "cat inputs/input"))))
  > EOF
  $ build() {
  >   dune build --root . --wait-for-filesystem-clock external.result tree.result
  > }
  $ misses() {
  >   dune trace cat | jq -cs '
  >     [ .[]
  >       | select(.cat == "cache" and .name == "workspace_local_miss")
  >       | .args.target | split("/") | last
  >       | select(. == "external.result" or . == "tree.result")
  >     ] | sort
  >   '
  > }
  $ build
  $ misses
  ["external.result","tree.result"]

Only child contents change, leaving the external directory's statistics alone.
Both targets are requested and both rules are invalidated.

  $ echo changed > ../external-inputs/input
  $ echo changed > inputs/input
  $ build
  $ misses
  ["external.result","tree.result"]
  $ cat _build/default/external.result _build/default/tree.result
  changed
  changed

Changing a child from an executable regular file to a symlink changes the
parent directory's stat, but the directory digest should also distinguish
those two file kinds.

  $ printf target > "$external/entry"
  $ chmod +x "$external/entry"
  $ echo referent > "$external/target"
  $ cat >> dune <<EOF
  > (rule
  >  (target entry-kind)
  >  (deps "$external")
  >  (action
  >   (with-stdout-to entry-kind (run dune_cmd stat kind "$external/entry"))))
  > EOF
  $ dune build --cache=disabled --wait-for-filesystem-clock entry-kind
  $ cat _build/default/entry-kind
  regular file
  $ rm "$external/entry"
  $ ln -s target "$external/entry"
  $ dune_cmd stat kind "$external/entry"
  symbolic link

CR: The symlink destination and the executable file's contents are the same
string. The digester hashes them the same way, leaving the result stale.

  $ dune build --cache=disabled --wait-for-filesystem-clock entry-kind
  $ cat _build/default/entry-kind
  regular file

A fresh build produces the correct result.

  $ dune build --cache=disabled --build-dir _build-fresh entry-kind
  $ cat _build-fresh/default/entry-kind
  symbolic link
