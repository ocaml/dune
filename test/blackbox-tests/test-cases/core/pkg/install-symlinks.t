Installing entries from a package's .install file should handle absolute
symlinks and multi-hop relative symlinks without failing with ENOENT.

  $ make_lockdir
  $ make_lockpkg foo <<'EOF'
  > (version 1.0.0)
  > (build
  >  (system
  >   "mkdir -p sub && echo real-content > sub/real && ln -s \"$PWD/sub/real\" abs_link && ln -s sub/real link2 && ln -s link2 link1 && printf 'share: [\n  \"abs_link\"\n  \"link1\"\n]\n' > foo.install"))
  > EOF

  $ build_pkg foo 2>&1 | censor
  
  $ cat _build/_private/default/.pkg/foo/target/share/foo/abs_link
  real-content
  $ cat _build/_private/default/.pkg/foo/target/share/foo/link1
  real-content
