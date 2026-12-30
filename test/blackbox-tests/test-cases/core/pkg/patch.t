Applying patches

  $ mkdir test-source
  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/test-source))
  > (build
  >  (progn
  >   (patch foo.patch)
  >   (system "cat foo.ml")))
  > EOF

  $ make_lockpkg_file test foo.patch <<EOF
  > diff --git a/foo.ml b/foo.ml
  > new file mode 100644
  > index 0000000..557db03
  > --- /dev/null
  > +++ b/foo.ml
  > @@ -0,0 +1 @@
  > +Hello World
  > EOF

  $ build_pkg test
  Hello World

Ed-format patches are not supported and should give a clear error:

  $ mkdir ed-test-source
  $ cat > ed-test-source/foo.ml <<EOF
  > original content
  > EOF
  $ make_lockpkg ed-test <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/ed-test-source))
  > (build
  >  (progn
  >   (patch foo.patch)
  >   (system "cat foo.ml")))
  > EOF

  $ make_lockpkg_file ed-test foo.patch <<EOF
  > 1c
  > new content
  > .
  > EOF

  $ build_pkg ed-test
  File "dune.lock/ed-test.pkg", line 5, characters 9-18:
  5 |   (patch foo.patch)
               ^^^^^^^^^
  Error: Could not parse the patch file. Only unified diff format is supported.
  Context diffs and ed commands are not supported.
  [1]

Demonstrate that the original source shouldn't be modified:

  $ test ! -e test-source/foo.ml

Patch action without a source stanza should give an informative error:

  $ make_lockpkg no-source <<EOF
  > (version 0.0.1)
  > (build
  >  (progn
  >   (patch foo.patch)
  >   (system "cat foo.ml")))
  > EOF

  $ make_lockpkg_file no-source foo.patch <<EOF
  > diff --git a/foo.ml b/foo.ml
  > index 557db03..a1fc8d2 100644
  > --- a/foo.ml
  > +++ b/foo.ml
  > @@ -1 +1 @@
  > -Hello World
  > +Patched World
  > EOF

CR-someday Alizter: This error should be more helpful, it currently tells us
what has failed but not why and how to fix it (stop patching an opam file
without sources).

  $ build_pkg no-source
  File "dune.lock/no-source.pkg", line 4, characters 9-18:
  4 |   (patch foo.patch)
               ^^^^^^^^^
  Error: Cannot edit file "foo.ml": file does not exist
  [1]

Errors from the part of a recipe that runs after its leading patches, which
are applied when the source is prepared, point at the lock directory in the
source tree:

  $ make_lockpkg residual <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/test-source))
  > (build
  >  (progn
  >   (patch foo.patch)
  >   (write-file /outside foo)))
  > EOF
  $ make_lockpkg_file residual foo.patch < ${source_lock_dir}/test.files/foo.patch

  $ build_pkg residual
  File "dune.lock/residual.pkg", line 6, characters 14-22:
  6 |   (write-file /outside foo)))
                    ^^^^^^^^
  Error: write-file /outside is outside the build directory. This is not
  allowed.
  [1]

A patch can edit a file that is read-only in an external (copy ...) source.
The patch applies to dune's copy of the source; the original file is left
untouched and still read-only:

  $ mkdir read-only-source
  $ echo 'Hello World' > read-only-source/foo.ml
  $ chmod a-w read-only-source/foo.ml
  $ make_lockpkg read-only < "${source_lock_dir}/no-source.pkg"
  $ append_to_lockpkg read-only <<EOF
  > (source (copy $PWD/read-only-source))
  > EOF
  $ make_lockpkg_file read-only foo.patch \
  >   < "${source_lock_dir}/no-source.files/foo.patch"

  $ build_pkg read-only
  Patched World
  $ cat read-only-source/foo.ml
  Hello World
  $ test -w read-only-source/foo.ml || echo read-only
  read-only

Empty patches are treated as a no-op, matching Opam behavior:

  $ mkdir empty-test-source
  $ cat > empty-test-source/foo.ml <<EOF
  > original content
  > EOF
  $ make_lockpkg empty-test <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/empty-test-source))
  > (build
  >  (progn
  >   (patch foo.patch)
  >   (system "cat foo.ml")))
  > EOF

  $ make_lockpkg_file empty-test foo.patch <<EOF
  > EOF

  $ build_pkg empty-test
  original content

A package can edit its sources in place without copying its dependencies'
installed outputs. In hardlink mode the dependency has two links: the installed
file and its link in the sandbox's install layout. In contrast, even a
nested source file gets a private, writable copy.

  $ make_lockpkg dep <<'EOF'
  > (version 0.0.1)
  > (install (system "echo dependency > %{pkg-self:bin}/marker"))
  > EOF
  $ mkdir -p edit-source/nested
  $ echo original > edit-source/nested/input
  $ make_lockpkg edit-test <<EOF
  > (version 0.0.1)
  > (depends dep)
  > (source (copy $PWD/edit-source))
  > (build
  >  (system
  >   "\| dune_cmd stat kind %{pkg:dep:bin}/marker
  >   "\| dune_cmd stat hardlinks %{pkg:dep:bin}/marker
  >   "\| dune_cmd stat kind nested/input
  >   "\| dune_cmd stat hardlinks nested/input
  >   "\| echo edited > nested/input
  >   "\| cat nested/input
  >  ))
  > EOF
  $ cat > hardlink-config <<'EOF'
  > (lang dune 3.25)
  > (sandboxing_preference none hardlink)
  > EOF
  $ pkg_dir=$(get_build_pkg_dir edit-test)
  $ dune build --cache=disabled --config-file hardlink-config \
  >   "$pkg_dir/_install"
  regular file
  2
  regular file
  1
  edited
  $ cat "$pkg_dir/nested/input"
  original

In symlink mode the dependency is a symlink. The source is a regular file
and editing it leaves the staged source intact.
Skip this case on Windows, where Dune does not support symlink sandboxing.

  $ cat > symlink-config <<'EOF'
  > (lang dune 3.25)
  > (sandboxing_preference none symlink)
  > EOF
  $ cat > symlink.expected <<'EOF'
  > symbolic link
  > 1
  > regular file
  > 1
  > edited
  > original
  > EOF
  $ os_type=$(ocamlc -config-var os_type)
  $ if [ "$os_type" != Win32 ]; then
  >   rm -r "$pkg_dir/_install" &&
  >   dune build --cache=disabled --config-file symlink-config \
  >     "$pkg_dir/_install" > symlink.out 2>&1 &&
  >   cat "$pkg_dir/nested/input" >> symlink.out &&
  >   diff symlink.expected symlink.out
  > fi

Leading patches apply in order. A file edited by two patches gets both edits,
a created file can be in a new directory, a deleted file is gone, and a renamed
file keeps its contents:

  $ mkdir chain-source
  $ printf 'one\ntwo\n' > chain-source/a
  $ echo doomed > chain-source/b
  $ echo moved > chain-source/c
  $ make_lockpkg chain <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/chain-source))
  > (build
  >  (progn
  >   (patch first.patch)
  >   (patch second.patch)
  >   (system "cat a new/d e && test ! -e b && test ! -e c")))
  > EOF
  $ make_lockpkg_file chain first.patch <<EOF
  > --- a/a
  > +++ b/a
  > @@ -1,2 +1,2 @@
  > -one
  > +ONE
  >  two
  > --- /dev/null
  > +++ b/new/d
  > @@ -0,0 +1 @@
  > +created
  > --- a/b
  > +++ /dev/null
  > @@ -1 +0,0 @@
  > -doomed
  > EOF
  $ make_lockpkg_file chain second.patch <<EOF
  > diff --git a/a b/a
  > --- a/a
  > +++ b/a
  > @@ -1,2 +1,2 @@
  >  ONE
  > -two
  > +TWO
  > diff --git a/c b/e
  > similarity index 100%
  > rename from c
  > rename to e
  > EOF
  $ build_pkg chain
  ONE
  TWO
  created
  moved

A hunk that does not match fails the build of the package. The error points at
the first leading patch, although the patch that failed is the second one:

  $ make_lockpkg_file chain second.patch <<EOF
  > --- a/a
  > +++ b/a
  > @@ -1 +1 @@
  > -three
  > +THREE
  > EOF
  $ build_pkg chain
  File "dune.lock/chain.pkg", line 5, characters 9-20:
  5 |   (patch first.patch)
               ^^^^^^^^^^^
  Error: Patch could not be applied to "a": hunk does not match file contents
  [1]
