Tools are solved from the version of the opam repository that the lock directory
of the project was solved from.

  $ mkrepo
  $ export XDG_CACHE_HOME="$PWD/dune-cache"
  $ release() {
  >   mkpkg project-dep $1 </dev/null
  >   for tool in foo ocamlformat; do
  >     mkpkg $tool $1 <<EOF
  > install: [
  >   [ "sh" "-c" "echo '#!/bin/sh' > %{bin}%/$tool" ]
  >   [ "sh" "-c" "echo 'echo $tool $1' >> %{bin}%/$tool" ]
  >   [ "sh" "-c" "chmod a+x %{bin}%/$tool" ]
  > ]
  > EOF
  >   done
  >   git -C mock-opam-repository add -A
  >   git -C mock-opam-repository commit --quiet -m "version $1"
  > }
  $ git -C mock-opam-repository init --quiet
  $ release 1

  $ make_named_package_project x 3.26 project-dep
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "git+file://$PWD/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > (tool_group
  >  (tools (foo (executables foo)))
  >  (lock_dir (repositories mock)))
  > EOF
  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - project-dep.1

A new release does not change the tools, whether they are already locked or not:

  $ dune tools exec foo
       Running 'foo'
  foo 1
  $ release 2
  $ dune tools exec foo
       Running 'foo'
  foo 1
  $ dune tools exec ocamlformat
       Running 'ocamlformat'
  ocamlformat 1

Locking the project again updates the tools:

  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - project-dep.2
  $ dune tools exec foo
       Running 'foo'
  foo 2
  $ dune tools exec ocamlformat
       Running 'ocamlformat'
  ocamlformat 2

This also works if two repositories have the same URL:

  $ cat >> dune-workspace <<EOF
  > (repository
  >  (name same)
  >  (url "git+file://$PWD/mock-opam-repository"))
  > EOF
  $ dune_cmd subst 'repositories mock' 'repositories mock same' dune-workspace
  $ dune pkg lock > /dev/null 2>&1
  $ release 3
  $ dune tools exec foo
       Running 'foo'
  foo 2

Without a lock directory in the source tree, the project and the tools follow the
repository:

  $ rm -r dune.lock
  $ release 4
  $ dune tools exec foo
       Running 'foo'
  foo 4
