Directories of PATH inside the build directory are removed from the
environment of build rules. An explicit entry of the workspace [paths] field
pointing there would be silently dropped, so it is rejected instead.

  $ cat > dune-project <<EOF
  > (lang dune 3.0)
  > EOF
  $ mkdir tools
  $ cat > tools/mytool <<EOF
  > #!/bin/sh
  > echo mytool
  > EOF
  $ chmod +x tools/mytool
  $ cat > dune <<EOF
  > (rule
  >  (with-stdout-to out (run mytool)))
  > EOF

Entries outside of the build directory are honored:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.0)
  > (context (default (paths (PATH tools :standard))))
  > EOF
  $ dune build ./out && cat _build/default/out
  mytool

An entry inside the build directory, relative or absolute, is rejected:

  $ mkdir -p _build/tools
  $ cp tools/mytool _build/tools/mytool
  $ cat > dune-workspace <<EOF
  > (lang dune 3.0)
  > (context (default (paths (PATH _build/tools :standard))))
  > EOF
  $ dune build ./out
  File "dune-workspace", line 2, characters 31-43:
  2 | (context (default (paths (PATH _build/tools :standard))))
                                     ^^^^^^^^^^^^
  Error: "_build/tools" is inside the build directory. Directories of PATH
  inside the build directory are not visible to build rules.
  [1]

  $ cat > dune-workspace <<EOF
  > (lang dune 3.0)
  > (context (default (paths (PATH $PWD/_build/tools :standard))))
  > EOF
  $ dune build ./out 2>&1 | grep -o 'not found in the tree\|is inside the build directory'
  is inside the build directory
  [1]

Entries reaching outside of the build directory through it are kept:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.0)
  > (context (default (paths (PATH _build/../tools :standard))))
  > EOF
  $ dune build ./out && cat _build/default/out
  mytool

Other variables are not concerned:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.0)
  > (context (default (paths (PATH tools :standard) (FOO _build/tools))))
  > EOF
  $ dune build ./out && cat _build/default/out
  mytool
