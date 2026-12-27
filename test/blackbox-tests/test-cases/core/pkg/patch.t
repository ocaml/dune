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
  Error: Could not parse the patch file. Only unified diff format is supported.
  Context diffs and ed commands are not supported.
  -> required by _build/_private/default/.pkg/ed-test/target
  [1]

Demonstrate that the original source shouldn't be modified:

  $ cat _build/_private/default/.pkg/test/source/foo.ml
  cat: _build/_private/default/.pkg/test/source/foo.ml: No such file or directory
  [1]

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
  Error: Cannot edit file "foo.ml": file does not exist
  -> required by _build/_private/default/.pkg/no-source/target
  [1]

Errors from an action that runs after a patch point at the lock directory in
the source tree:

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

A package can edit its own sources in place without copying or linking the
installed outputs of its dependencies into the sandbox. In hardlink mode the
dependency is not linked into the sandbox at all (1 hardlink), while even a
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
  >   "$pkg_dir/target"
  regular file
  1
  regular file
  1
  edited
  $ cat "$pkg_dir/source/nested/input"
  original

In symlink mode the dependency is also accessed directly as a regular file
outside the sandbox, while the package's source file is a private regular file
and editing it leaves the staged source intact.
Skip this case on Windows, where Dune does not support symlink sandboxing.

  $ cat > symlink-config <<'EOF'
  > (lang dune 3.25)
  > (sandboxing_preference none symlink)
  > EOF
  $ cat > symlink.expected <<'EOF'
  > regular file
  > 1
  > regular file
  > 1
  > edited
  > original
  > EOF
  $ os_type=$(ocamlc -config-var os_type)
  $ if [ "$os_type" != Win32 ]; then
  >   rm -r "$pkg_dir/target" &&
  >   dune build --cache=disabled --config-file symlink-config \
  >     "$pkg_dir/target" > symlink.out 2>&1 &&
  >   cat "$pkg_dir/source/nested/input" >> symlink.out &&
  >   diff symlink.expected symlink.out
  > fi

Patches apply in order. A file edited by two patches gets both edits,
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

A hunk that does not match fails the build of the package. The error does not
say which patch failed:

  $ make_lockpkg_file chain second.patch <<EOF
  > --- a/a
  > +++ b/a
  > @@ -1 +1 @@
  > -three
  > +THREE
  > EOF
  $ build_pkg chain
  Error: Patch could not be applied to "a": hunk does not match file contents
  -> required by _build/_private/default/.pkg/chain/target
  [1]

Create and delete patches without a/ b/ directory prefixes (p=0):

  $ mkdir p0-source
  $ echo doomed > p0-source/bar.ml
  $ make_lockpkg p0-create-delete <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/p0-source))
  > (build
  >  (progn
  >   (patch p0.patch)
  >   (system "cat foo.ml && test ! -e bar.ml")))
  > EOF
  $ make_lockpkg_file p0-create-delete p0.patch <<EOF
  > --- /dev/null
  > +++ foo.ml
  > @@ -0,0 +1 @@
  > +created
  > --- bar.ml
  > +++ /dev/null
  > @@ -1 +0,0 @@
  > -doomed
  > EOF
  $ build_pkg p0-create-delete
  created

Hunk body lines starting with "-- " and "++ " (which look like "--- " and
"+++ " in the diff) must not confuse prefix detection or trigger path
validation errors:

  $ mkdir hunk-body-prefix-source
  $ printf '%s\n' '-- t' > hunk-body-prefix-source/foo.ml
  $ make_lockpkg hunk-body-prefix <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/hunk-body-prefix-source))
  > (build
  >  (progn
  >   (patch hunk.patch)
  >   (system "cat foo.ml")))
  > EOF
  $ make_lockpkg_file hunk-body-prefix hunk.patch <<EOF
  > diff --git a/foo.ml b/foo.ml
  > --- a/foo.ml
  > +++ b/foo.ml
  > @@ -1 +1 @@
  > --- t
  > +++ r
  > EOF
  $ build_pkg hunk-body-prefix
  Error: Cannot edit file "a/foo.ml": file does not exist
  -> required by _build/_private/default/.pkg/hunk-body-prefix/target
  [1]

  $ mkdir hunk-body-abs-source
  $ printf '%s\n' '-- /etc/passwd' > hunk-body-abs-source/foo.ml
  $ make_lockpkg hunk-body-abs <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/hunk-body-abs-source))
  > (build
  >  (progn
  >   (patch hunk.patch)
  >   (system "cat foo.ml")))
  > EOF
  $ make_lockpkg_file hunk-body-abs hunk.patch <<EOF
  > diff --git a/foo.ml b/foo.ml
  > --- a/foo.ml
  > +++ b/foo.ml
  > @@ -1 +1 @@
  > --- /etc/passwd
  > +++ /etc/passwd
  > EOF
  $ build_pkg hunk-body-abs 2>&1 | sed 's|_build/\.sandbox/[^/]*/|_build/.sandbox/<hash>/|'
  File "_build/.sandbox/<hash>/_private/default/.pkg/hunk-body-abs/source/hunk.patch", line 1, characters 0-0:
  Error: Absolute path "/etc/passwd" in patch file is not allowed.
  [1]
