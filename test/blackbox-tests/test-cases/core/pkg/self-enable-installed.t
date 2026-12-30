In opam, unqualified %{enable}% is undefined (expands to "") because `enable`
only works with a package qualifier (e.g. %{_:enable}%), and %{installed}% /
%{_:installed}% are false during a fresh install (making %{_:enable}% expand
to "disable").

Dune currently diverges in both build commands and substs files:

  $ mkrepo
  $ mkpkg foo <<'EOF'
  > substs: ["out.txt"]
  > build: [
  >   ["echo" "cmd: enable=%{enable}% _:enable=%{_:enable}% installed=%{installed}% _:installed=%{_:installed}%"]
  >   ["cat" "out.txt"]
  > ]
  > EOF

  $ solve foo
  Solution for dune.lock:
  - foo.0.0.1
  $ append_to_lockpkg foo.0.0.1 <<EOF
  > (source (copy $PWD/source))
  > EOF

  $ mkdir source
  $ cat > source/out.txt.in <<'EOF'
  > subst: enable=%{enable}% _:enable=%{_:enable}% installed=%{installed}% _:installed=%{_:installed}%
  > EOF

  $ build_pkg foo
  cmd: enable=disable _:enable=disable installed=false _:installed=false
  subst: enable=disable _:enable=disable installed=false _:installed=false

In opam, self-references by explicit package name (%{bar:installed}%,
%{bar:enable}%) also evaluate to false / disable during build, while installed
dependencies (%{dep:installed}%, %{dep:enable}%) evaluate to true / enable:

  $ mkpkg dep <<'EOF'
  > EOF
  $ mkpkg bar <<'EOF'
  > depends: ["dep"]
  > substs: ["out.txt"]
  > build: [
  >   ["echo" "cmd: bar:installed=%{bar:installed}% bar:enable=%{bar:enable}% dep:installed=%{dep:installed}% dep:enable=%{dep:enable}%"]
  >   ["cat" "out.txt"]
  > ]
  > EOF

  $ solve bar
  Solution for dune.lock:
  - bar.0.0.1
  - dep.0.0.1
  $ append_to_lockpkg bar.0.0.1 <<EOF
  > (source (copy $PWD/bar-source))
  > EOF

  $ mkdir bar-source
  $ cat > bar-source/out.txt.in <<'EOF'
  > subst: bar:installed=%{bar:installed}% bar:enable=%{bar:enable}% dep:installed=%{dep:installed}% dep:enable=%{dep:enable}%
  > EOF

  $ build_pkg bar
  cmd: bar:installed=false bar:enable=disable dep:installed=true dep:enable=enable
  subst: bar:installed=false bar:enable=disable dep:installed=true dep:enable=enable
