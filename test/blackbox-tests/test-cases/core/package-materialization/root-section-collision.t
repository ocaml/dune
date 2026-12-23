When two packages in the same (deps (package ...)) set install a file
to the same un-namespaced destination in a _root section (lib_root,
share_root, libexec_root), the layout materialization fails with a
user error naming the conflicting packages and entry.

  $ make_dune_project 3.24
  $ cat >>dune-project <<'EOF'
  > (package (name pkg-a))
  > (package (name pkg-b))
  > EOF

  $ mkdir pkg-a-src pkg-b-src

Both packages install a file named "topfind" to lib_root:

  $ echo "from pkg-a" > pkg-a-src/topfind
  $ cat >pkg-a-src/dune <<'EOF'
  > (install (section lib_root) (files topfind) (package pkg-a))
  > EOF

  $ echo "from pkg-b" > pkg-b-src/topfind
  $ cat >pkg-b-src/dune <<'EOF'
  > (install (section lib_root) (files topfind) (package pkg-b))
  > EOF

  $ cat >dune <<'EOF'
  > (rule
  >  (deps (package pkg-a) (package pkg-b))
  >  (target out)
  >  (action (with-stdout-to %{target} (echo "ok"))))
  > EOF

The materialization step fails with a user error naming the two
conflicting packages and the install entry:

  $ dune build out
  Error: "pkg-a" and "pkg-b" both install "topfind" to section lib_root.
  The lib_root, share_root, and libexec_root sections install directly to the
  section root with no per-package subdirectory, so file names must be unique
  across the set of packages a rule depends on.
  -> required by _build/default/out
  Hint: Rename one of the install entries.
  [1]

If [pkg-b] depends on [pkg-a], does its file take precedence? Read topfind
from the first directory on OCAMLPATH to see which file the rule gets:

  $ sed -i.bak 's/(package (name pkg-b))/(package (name pkg-b) (depends pkg-a))/' dune-project
  $ cat >dune <<'EOF'
  > (rule
  >  (deps (package pkg-a) (package pkg-b))
  >  (target out)
  >  (action (with-stdout-to %{target} (system "cat \"${OCAMLPATH%%:*}/topfind\""))))
  > EOF

Without a lock directory, the dependencies of workspace packages are not
known, and the collision remains:

  $ dune build out 2>&1 | head -1
  Error: "pkg-a" and "pkg-b" both install "topfind" to section lib_root.
  [1]

The collision persists even with a lock directory:

  $ mkdir dune.lock
  $ cat >dune.lock/lock.dune <<'EOF'
  > (lang package 0.1)
  > (repositories (complete true))
  > EOF
  $ dune build out 2>&1 | head -1
  Error: "pkg-a" and "pkg-b" both install "topfind" to section lib_root.
  [1]
  $ cat _build/default/out
  cat: _build/default/out: No such file or directory
  [1]
