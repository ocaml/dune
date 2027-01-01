A valid symlink target that later becomes dangling when its referent is removed
breaks incremental builds when that path is replaced by a source directory.

  $ make_dune_project 3.24

  $ mkdir other
  $ echo a > other/a
  $ cat > dune <<'EOF'
  > (rule
  >  (target sub)
  >  (deps other/a)
  >  (action (bash "ln -s other/a sub")))
  > EOF

  $ dune build sub

Remove `other/a` and build `other/b` so `_build/default/other/a` is cleaned up
and `_build/default/sub` becomes a dangling symlink; then replace the rule with
a source directory `sub/`:

  $ rm other/a dune
  $ echo b > other/b
  $ mkdir -p sub/a
  $ echo x > sub/x
  $ echo ax > sub/a/x
  $ dune build other/b

CR: 1-level build fails with `ENOENT` because `opendir` returns `ENOENT` on the
dangling symlink and `Fpath.mkdir` returns `Already_exists`:

  $ dune build sub/x
  Error: open(_build/default/sub/x): No such file or directory
  [1]

CR: 2-level build crashes with an internal `Code_error`:

  $ dune build sub/a/x 2>&1 | grep -E 'Internal error!|failed to create parent directory'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
    ("failed to create parent directory", { t_s = "_build/default/sub/a" })
  [1]
