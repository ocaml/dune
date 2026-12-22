  $ dune build foo --build-dir _foobar/ && find _foobar | grep -v '/[.]' | LANG=C sort
  _foobar
  _foobar/default
  _foobar/default/foo
  _foobar/trace.csexp

  $ rm -rf _foobar

  $ dune build foo --build-dir .
  Error: Invalid build directory: .
  The build directory must be an absolute path or a sub-directory of the root
  of the workspace.
  [1]

  $ dune build foo --build-dir src/foo
  Error: Invalid build directory: src/foo
  The build directory must be an absolute path or a sub-directory of the root
  of the workspace.
  [1]

  $ mkdir project
  $ cp dune dune-project project/

Maybe this case should be supported?

  $ (cd project && dune build foo --build-dir ../build)
  Error: path outside the workspace: ../build from .
  [1]

Test with build directory being an absolute path

  $ X=$PWD/build
  $ (cd project && dune build foo --build-dir $X)
  $ find build | grep -v '/[.]' | LANG=C sort
  build
  build/default
  build/default/foo
  build/trace.csexp

  $ rm -rf build

Test with a build directory that doesn't start with _

  $ touch pkg.opam
  $ dune build --build-dir build pkg.opam
  $ dune build --build-dir build

The build directory can also be set in the workspace file.

  $ cat >dune-workspace <<EOF
  > (lang dune 3.26)
  > (build_dir _workspace-build)
  > EOF
  $ dune build foo && find _workspace-build | grep -v '/[.]' | LANG=C sort
  _workspace-build
  _workspace-build/default
  _workspace-build/default/foo
  _workspace-build/trace.csexp

The command line takes precedence over the workspace file.

  $ rm -rf _workspace-build
  $ dune build foo --build-dir _cli-build
  $ test -f _cli-build/default/foo && test ! -e _workspace-build/default/foo

Absolute paths are supported in the workspace file too.

  $ cat >dune-workspace <<EOF
  > (lang dune 3.26)
  > (build_dir $PWD/_absolute-workspace-build)
  > EOF
  $ dune build foo
  $ test -f _absolute-workspace-build/default/foo
