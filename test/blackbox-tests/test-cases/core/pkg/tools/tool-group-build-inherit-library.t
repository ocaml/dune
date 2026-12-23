A tool in an inheriting group that links a library from the project.

bar is a library and foo is a program that uses it:

  $ mkdir bar
  $ cat > bar/dune-project <<EOF
  > (lang dune 3.13)
  > (package (name bar))
  > EOF
  $ cat > bar/bar.ml <<EOF
  > let greet () = print_endline "hello from bar"
  > EOF
  $ cat > bar/dune <<EOF
  > (library
  >  (public_name bar))
  > EOF
  $ tar cf bar.tar bar
  $ rm -r bar

  $ mkdir foo
  $ cat > foo/dune-project <<EOF
  > (lang dune 3.13)
  > (package (name foo))
  > EOF
  $ cat > foo/foo.ml <<EOF
  > let () = Bar.greet ()
  > EOF
  $ cat > foo/dune <<EOF
  > (executable
  >  (public_name foo)
  >  (libraries bar))
  > EOF
  $ tar cf foo.tar foo
  $ rm -r foo

  $ mkrepo
  $ mkpkg bar <<EOF
  > build: [ "dune" "build" "-p" name "@install" ]
  > url {
  >  src: "file://$PWD/bar.tar"
  >  checksum: [ "md5=$(md5sum bar.tar | cut -f1 -d' ')" ]
  > }
  > EOF
  $ mkpkg foo <<EOF
  > depends: [ "bar" ]
  > build: [ "dune" "build" "-p" name "@install" ]
  > url {
  >  src: "file://$PWD/foo.tar"
  >  checksum: [ "md5=$(md5sum foo.tar | cut -f1 -d' ')" ]
  > }
  > EOF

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
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.1

  $ dune tools install foo
  Solution for _build/.dev-tools.locks/foo:
  - bar.0.0.1
  - foo.0.0.1


foo compiles against the bar of the project, and its binary is installed:

  $ dune build _build/_private/default/.dev-tool/foo/foo/target
  $ _build/_private/default/.dev-tool/foo/foo/target/bin/foo
  hello from bar

The group built only foo. bar is the project's build, not a second copy:

  $ ls _build/_private/default/.dev-tool/foo
  foo
