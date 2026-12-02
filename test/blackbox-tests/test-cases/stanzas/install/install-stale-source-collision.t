When an Empty context (such as _build/install) has a subdirectory whose
relative path happens to match a directory in the source tree
(e.g. default/share/foo/sub), replacing an installed file with a directory
must still clean up the stale file in the parent directory.

  $ cat >dune-project <<EOF
  > (lang dune 3.11)
  > (package (name foo))
  > EOF

  $ mkdir -p default/share/foo/sub
  $ touch a.txt

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (a.txt as sub)))
  > EOF

  $ dune build foo.install

Now replace the installed file "sub" with a file inside a directory "sub/b.txt":

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (a.txt as sub/b.txt)))
  > EOF

  $ dune build foo.install
  Error: symlink(_build/install/default/share/foo/sub/b.txt): Not a directory
  -> required by _build/install/default/share/foo/sub/b.txt
  -> required by _build/default/foo.install
  [1]
