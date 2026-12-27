Workspace cache behavior across repeated directory-target rebuilds with
distinct filenames (each rebuild invalidates the previous subtree).

  $ cat > dune-project <<'EOF'
  > (lang dune 3.0)
  > (using directory-targets 0.1)
  > EOF
  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir out))
  >  (deps version)
  >  (action
  >   (bash
  >    "\| v=$(cat version)
  >    "\| echo "building-$v"
  >    "\| mkdir -p out
  >    "\| i=1
  >    "\| while [ "$i" -le 50 ]; do
  >    "\|   n=$(printf '%02d' "$i")
  >    "\|   printf '%s-%s\n' "$v" "$n" > "out/file_${v}_${n}"
  >    "\|   i=$((i + 1))
  >    "\| done
  >   )))
  > EOF

Build once and record the baseline _build/.db size:

  $ echo 01 > version
  $ dune build out
  building-01
  $ size1=$(wc -c < _build/.db)

Rebuild the directory target repeatedly with distinct filenames so each rebuild
invalidates the previous subtree:

  $ for v in 02 03 04 05 06 07 08 09 10; do
  >   echo "$v" > version
  >   dune build out
  > done
  building-02
  building-03
  building-04
  building-05
  building-06
  building-07
  building-08
  building-09
  building-10
  $ size10=$(wc -c < _build/.db)

Inspect invalidated_subtrees, stale digests, and _build/.db growth:

  $ dune internal dump _build/.db > db.dump 2>&1
  $ grep -A 2 'invalidated_subtrees =' db.dump
      ; invalidated_subtrees = map { "default/out" : 10 }
      ; generation = 10
      }
  $ grep -q 'file_01_01' db.dump && echo "stale present" || echo "stale pruned"
  stale present
  $ grep -q 'file_10_01' db.dump && echo "latest present"
  latest present
  $ [ "$size10" -lt $((size1 * 2)) ] && echo "bounded" || echo "grew"
  grew

Verify the cached rebuild still hits:

  $ dune build out
