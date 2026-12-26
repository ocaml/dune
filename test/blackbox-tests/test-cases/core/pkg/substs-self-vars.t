Unqualified self package variables (such as %{dev}%, %{installed}%, %{enable}%)
in opam .in substitution files should resolve against the package itself rather
than expanding to empty strings.

  $ make_lockdir
  $ make_lockpkg foo <<'EOF'
  > (version 1.0.0)
  > (build
  >  (progn
  >   (substitute out.txt.in out.txt)
  >   (run cat out.txt)))
  > EOF
  $ make_lockpkg_file foo out.txt.in <<'EOF'
  > name=%{name}%
  > version=%{version}%
  > dev=%{dev}%
  > installed=%{installed}%
  > enable=%{enable}%
  > EOF

  $ build_pkg foo
  name=foo
  version=1.0.0
  dev=false
  installed=false
  enable=disable
