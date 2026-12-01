Additional files overlaid on top of the source can be found in the
%pkg.files/ directory:

  $ mkdir test-source
  $ touch test-source/foo

  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (source
  >  (copy $PWD/test-source))
  > (build
  >  (system "echo foo:; cat foo; echo bar:; cat bar"))
  > EOF

  $ make_lockpkg_file test foo <<EOF
  > foo from test.files
  > EOF
  $ make_lockpkg_file test bar <<EOF
  > bar from test.files
  > EOF

  $ build_pkg test
  foo:
  foo from test.files
  bar:
  bar from test.files

Source-tree overlays now use Source_tree enumeration, so workspace filtering
also applies to package inputs. Previously, the files in the following cases
were copied. It is not yet clear whether this filtering is desirable, but the
change is acceptable for now.

Overlay files in hidden subdirectories are omitted.

  $ make_dune_project 3.26
  $ mkdir -p dune.lock/hidden.files/.config
  $ echo hidden-present > dune.lock/hidden.files/.config/payload
  $ make_lockpkg hidden <<'EOF'
  > (version 1)
  > (build
  >  (system "cat .config/payload 2>/dev/null || echo missing-hidden"))
  > EOF
  $ build_pkg hidden
  missing-hidden

Excluding the lock directory also excludes its overlay files, even when package
management is explicitly enabled.

  $ make_lockpkg ignored <<'EOF'
  > (version 1)
  > (build
  >  (system "cat payload 2>/dev/null || echo missing-ignored"))
  > EOF
  $ make_lockpkg_file ignored payload <<'EOF'
  > ignored-present
  > EOF
  $ cat > dune-workspace <<'EOF'
  > (lang dune 3.26)
  > (pkg enabled)
  > EOF
  $ echo '(dirs test-source)' > dune
  $ build_pkg ignored
  missing-ignored

With gitignore filtering enabled, matching overlay files are also omitted.

  $ echo '(dirs :standard)' > dune
  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (gitignore enable)
  > EOF
  $ echo '*.patch' > .gitignore
  $ make_lockpkg filtered <<'EOF'
  > (version 1)
  > (build
  >  (system "cat payload.patch 2>/dev/null || echo missing-filtered"))
  > EOF
  $ make_lockpkg_file filtered payload.patch <<'EOF'
  > filtered-present
  > EOF
  $ build_pkg filtered
  missing-filtered
