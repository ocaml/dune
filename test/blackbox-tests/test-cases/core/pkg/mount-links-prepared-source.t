Files of a mounted package whose source is prepared by a rule are hard links
to the prepared files, not copies.

  $ mkdir -p _source/data
  $ cat > _source/dune-project <<'EOF'
  > (lang dune 3.26)
  > (package (name foo) (dir .))
  > EOF
  $ cat > _source/dune <<'EOF'
  > (rule
  >  (deps (source_tree data))
  >  (target out)
  >  (action (system "cat data/a data/b > out && echo built")))
  > EOF
  $ echo a > _source/data/a
  $ echo original > _source/data/b
  $ echo overlay > _overlay
  $ make_named_package_project main 3.26 foo
  $ cat > dune-workspace <<'EOF'
  > (lang dune 3.26)
  > (pkg enabled)
  > EOF
  $ make_lockdir
  $ make_lockpkg foo <<EOF
  > (version 1.0)
  > (source (copy $PWD/_source))
  > (extra_sources (data/b (copy $PWD/_overlay)))
  > (build (progn (patch update.patch) (run false)))
  > EOF
  $ make_lockpkg_file foo update.patch <<'EOF'
  > --- a/data/b
  > +++ b/data/b
  > @@ -1 +1 @@
  > -overlay
  > +patched
  > EOF

  $ dune build _build/default/.pkg/foo/out
  built
  $ cat _build/default/.pkg/foo/out
  a
  patched

The mounted files share their inode with the prepared source.

  $ dune_cmd stat hardlinks _build/default/.pkg/foo/data/b
  2
  $ dune_cmd stat permissions _build/default/.pkg/foo/data/b
  444

Re-running the preparation with identical results does not re-run the rule
that depends on the mounted files. Changing the overlaid original only changes
the input of the preparation.

  $ echo changed > _source/data/b
  $ DUNE_TRACE=source_copy dune build _build/default/.pkg/foo/out
  $ cat _build/default/.pkg/foo/out
  a
  patched
  $ dune_cmd stat hardlinks _build/default/.pkg/foo/data/b
  2

Both mounted files are linked again to the re-run preparation's new files.

  $ dune trace cat | jq -r '
  >   select(.cat == "source_copy" and (.args.dst | test("[.]pkg/foo/data/")))
  >   | "\(.args.dst) \(.args.result)"' | sort
  _build/default/.pkg/foo/data/a linked
  _build/default/.pkg/foo/data/b linked

Other links to the shared inode, such as a consumer sandboxed with hard links,
change its ctime. The mounted files are still links to the prepared files, so
the next build keeps them.

  $ cat > dune <<'EOF'
  > (rule
  >  (deps .pkg/foo/data/a .pkg/foo/data/b)
  >  (target consumer)
  >  (action (system "cat .pkg/foo/data/a .pkg/foo/data/b > consumer")))
  > EOF
  $ dune build --sandbox hardlink consumer
  $ DUNE_TRACE=source_copy dune build --sandbox hardlink consumer
  $ dune trace cat | jq -r '
  >   select(.cat == "source_copy" and (.args.dst | test("[.]pkg/foo/data/")))
  >   | "\(.args.dst) \(.args.result)"' | sort
  _build/default/.pkg/foo/data/a cached
  _build/default/.pkg/foo/data/b cached

A mounted file removed by hand is linked again.

  $ rm -f _build/default/.pkg/foo/data/a
  $ dune build consumer
  $ dune_cmd stat hardlinks _build/default/.pkg/foo/data/a
  2
