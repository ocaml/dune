Building a tool group that inherits a context.

  $ mkrepo
  $ mkpkg bar <<EOF
  > EOF
  $ mkpkg baz <<EOF
  > EOF
  $ mkpkg foo <<EOF
  > depends: [ "bar" "baz" ]
  > build: [ "sh" "-c" "echo foo built with bar.%{bar:version}%" ]
  > EOF
  $ mkpkg qux <<EOF
  > depends: [ "bar" ]
  > build: [ "sh" "-c" "echo qux built with bar.%{bar:version}%" ]
  > EOF

The project depends on bar; the group adds foo, which needs bar and baz:

  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends bar))
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > (tool_group
  >  (tools foo)
  >  (inherit (context default)))
  > (tool_group
  >  (tools qux)
  >  (inherit (context default)))
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.1

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - bar.0.0.1
  - baz.0.0.1
  - foo.0.0.1
  foo built with bar.0.0.1


Building foo uses the bar of the project. The group builds only the packages
it adds, and bar is built once, among the project's packages:

  $ dune build _build/_private/default/.dev-tool/foo/foo/target
  $ ls _build/_private/default/.dev-tool/foo
  baz
  foo
  $ ls _build/_private/default/.pkg
  bar

Building again does nothing:

  $ dune build _build/_private/default/.dev-tool/foo/foo/target

A second group that also needs bar uses the same one:

  $ dune tools install qux
  Solution for _build/.dev-tools.locks/qux:
  - bar.0.0.1
  - qux.0.0.1
  qux built with bar.0.0.1

  $ dune build _build/_private/default/.dev-tool/qux/qux/target
  $ ls _build/_private/default/.dev-tool/qux
  qux
  $ ls _build/_private/default/.pkg
  bar

After the project moves to a newer bar, the group still builds from its own
lock directory. It keeps bar.0.0.1 and now builds it itself:

  $ mkpkg bar 0.0.2 <<EOF
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.2

  $ dune build _build/_private/default/.dev-tool/foo/foo/target
  foo built with bar.0.0.1
  $ ls _build/_private/default/.dev-tool/foo
  bar
  baz
  foo

Installing the group again moves it to the project's bar:

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - bar.0.0.2
  - baz.0.0.1
  - foo.0.0.1
  foo built with bar.0.0.2
  $ dune build _build/_private/default/.dev-tool/foo/foo/target

A package can come with extra files, which are not part of its description in
the lock directory. patched prints such a file when it is built:

  $ mkpkg patched <<EOF
  > build: [ "sh" "-c" "cat message.txt" ]
  > EOF
  $ files=mock-opam-repository/packages/patched/patched.0.0.1/files
  $ mkdir $files
  $ echo original > $files/message.txt
  $ mkpkg usespatched <<EOF
  > depends: [ "patched" ]
  > EOF

The project locks patched, then the file changes in the repository, then the
group is installed:

  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends patched))
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > (tool_group
  >  (tools usespatched)
  >  (inherit (context default)))
  > EOF
  $ dune pkg lock > /dev/null 2>&1
  $ echo changed > $files/message.txt

The two lock directories describe patched in the same way but hold different
files, so the group builds its own patched, from the changed file:

  $ dune tools install usespatched
  Solution for _build/.dev-tools.locks/usespatched:
  - patched.0.0.1
  - usespatched.0.0.1
  changed
  $ ls _build/_private/default/.dev-tool/usespatched
  patched
  usespatched
