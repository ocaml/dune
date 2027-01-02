Test behavior when targeting artifacts of a disabled library

  $ mkdir -p a b
  $ make_dune_project 3.13

  $ cat > dune << EOF
  > (library
  >  (name foo)
  >  (enabled_if false))
  > EOF
  $ cat > foo.ml <<EOF
  > let x = "foo"
  > EOF

  $ dune build %{cmo:foo}
  File "command line", line 1, characters 0-10:
  Error: Module Foo does not exist.
  Library "foo" in this directory is disabled by its enabled_if field.
  [1]

The same with a public library:

  $ cat >> dune-project << EOF
  > (package (name pkg))
  > EOF
  $ cat > dune << EOF
  > (library
  >  (name foo)
  >  (public_name pkg.foo)
  >  (enabled_if false))
  > EOF

  $ dune build %{cmo:foo}
  File "command line", line 1, characters 0-10:
  Error: Module Foo does not exist.
  Library "pkg.foo" in this directory is disabled by its enabled_if field.
  [1]

Two disabled libraries that both contain the module are both listed:

  $ cat > dune << EOF
  > (library
  >  (name foo)
  >  (enabled_if false))
  > (library
  >  (name bar)
  >  (enabled_if false))
  > EOF

  $ dune build %{cmo:foo}
  File "command line", line 1, characters 0-10:
  Error: Module Foo does not exist.
  Library "foo" in this directory is disabled by its enabled_if field.
  Library "bar" in this directory is disabled by its enabled_if field.
  [1]

When the library is enabled, a missing module is reported alone:

  $ cat > dune << EOF
  > (library
  >  (name foo))
  > EOF

  $ dune build %{cmo:bar}
  File "command line", line 1, characters 0-10:
  Error: Module Bar does not exist.
  [1]

A disabled library is found even when an enabled library elsewhere has the
same name:

  $ mv foo.ml a/
  $ touch b/foo.ml
  $ cat > a/dune << EOF
  > (library
  >  (name foo)
  >  (enabled_if false))
  > EOF
  $ cat > b/dune << EOF
  > (library
  >  (name foo))
  > EOF
  $ cat > dune << EOF
  > EOF

  $ dune build %{cmo:a/foo}
  File "command line", line 1, characters 0-12:
  Error: Module Foo does not exist.
  Library "foo" in this directory is disabled by its enabled_if field.
  [1]
