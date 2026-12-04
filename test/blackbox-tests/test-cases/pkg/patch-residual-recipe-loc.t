Locations of errors from the part of a recipe that runs after its leading
patches, which are applied when the source is prepared. They should point at
the lock directory in the source tree, as for a recipe without a patch.

  $ mkdir test-source
  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/test-source))
  > (build
  >  (progn
  >   (patch foo.patch)
  >   (write-file /outside foo)))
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
  File "_build/_private/default/.lock/dune.lock/test.pkg", line 6, characters 14-22:
  6 |   (write-file /outside foo)))
                    ^^^^^^^^
  Error: write-file /outside is outside the build directory. This is not
  allowed.
  [1]

The same recipe without a patch:

  $ make_lockpkg unpatched <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/test-source))
  > (build
  >  (progn
  >   (write-file /outside foo)))
  > EOF

  $ build_pkg unpatched
  File "dune.lock/unpatched.pkg", line 5, characters 14-22:
  5 |   (write-file /outside foo)))
                    ^^^^^^^^
  Error: write-file /outside is outside the build directory. This is not
  allowed.
  [1]
