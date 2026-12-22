The root rule needs only independent-tool. The client explicitly depends on
consumer, which depends on bridge, which needs a file installed by the
workspace package ws. Building that file requires looking up sh at the root.

  $ make_dune_project 3.26
  $ cat >> dune-project <<'EOF'
  > (package (name ws))
  > (package (name client) (dir client) (allow_empty) (depends consumer))
  > EOF
  $ cat > dune <<'EOF'
  > (rule
  >  (target data)
  >  (action (with-stdout-to %{target} (run sh -c "echo data"))))
  > (install (package ws) (section share) (files data))
  > (rule (alias probe) (action (run independent-tool)))
  > EOF
  $ make_dir_with_dune client <<'EOF'
  > (rule (alias probe) (action (run consumer-tool)))
  > EOF
  $ make_lockdir
  $ make_lockpkg bridge <<'EOF'
  > (version 1)
  > (depends ws)
  > (build (run cat %{pkg:ws:share}/data))
  > EOF
  $ for pkg in independent consumer; do
  >   make_lockpkg "$pkg" <<EOF
  > (version 1)
  > (install
  >  (progn
  >   (write-file %{bin}/$pkg-tool "#!/bin/sh\necho $pkg\n")
  >   (run chmod +x %{bin}/$pkg-tool)))
  > EOF
  > done
  $ echo '(depends bridge)' >> dune.lock/consumer.pkg

Both builds currently fail during lockdir validation. The binary lookup cycle
only becomes apparent once #18547 allows bridge to depend on ws: looking up
an unrelated tool at the root builds bridge to discover its binaries, which
requires installing ws and looking up sh in the same directory.

  $ dune build @@probe
  File "dune.lock/bridge.pkg", line 2, characters 9-11:
  The package "bridge" depends on the package "ws", but "ws" does not appear in
  the lockdir dune.lock.
  Error: At least one package dependency is itself not present as a package in
  the lockdir dune.lock.
  Hint: This could indicate that the lockdir is corrupted. Delete it and then
  regenerate it by running: 'dune pkg lock'
  [1]

  $ dune build @client/probe
  File "dune.lock/bridge.pkg", line 2, characters 9-11:
  The package "bridge" depends on the package "ws", but "ws" does not appear in
  the lockdir dune.lock.
  Error: At least one package dependency is itself not present as a package in
  the lockdir dune.lock.
  Hint: This could indicate that the lockdir is corrupted. Delete it and then
  regenerate it by running: 'dune pkg lock'
  [1]
