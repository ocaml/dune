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
  cmd: enable=enable _:enable=enable installed=true _:installed=true
  subst: enable=enable _:enable=enable installed=true _:installed=true
