Updating a tool from a git opam repository while dune runs in watch mode.

  $ mkrepo
  $ git -C mock-opam-repository init --quiet
  $ release() {
  >   mkpkg foo $1 <<EOF
  > install: [
  >   [ "sh" "-c" "echo '#!/bin/sh' > %{bin}%/foo" ]
  >   [ "sh" "-c" "echo 'echo foo $1' >> %{bin}%/foo" ]
  >   [ "sh" "-c" "chmod a+x %{bin}%/foo" ]
  > ]
  > EOF
  >   git -C mock-opam-repository add -A
  >   git -C mock-opam-repository commit --quiet -m "version $1"
  > }
  $ require() {
  >   cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (repository
  >  (name mock)
  >  (url "git+file://$PWD/mock-opam-repository"))
  > (tool_group
  >  (tools (foo (= $1) (executables foo)))
  >  (lock_dir (repositories mock)))
  > EOF
  > }
  $ make_dune_project 3.26

  $ release 1
  $ require 1
  $ start_dune
  $ dune tools exec foo 2> /dev/null
  foo 1

The running dune does not see a version released after it started, see #19272:

  $ release 2
  $ require 2
  $ dune tools exec foo 2>&1 | grep -o "Couldn't solve"
  Couldn't solve
  [1]

  $ stop_dune > /dev/null

Without it, the new version is used:

  $ dune tools exec foo 2> /dev/null
  foo 2
