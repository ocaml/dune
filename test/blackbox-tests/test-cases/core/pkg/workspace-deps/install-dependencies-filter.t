A locked package depends on a workspace package. The workspace package is built
once, against the lockdir as solved with the qualifiers of the workspace. The
locked package gets that build together with the packages the lockdir selected
for it, except those its dependencies name only for its own tests, docs or dev
setup.

  $ mkrepo

The locked package reports which tools its build finds:

  $ mkpkg consumer <<'EOF'
  > depends: [ "ws" ]
  > build: [ "sh" "-c" "for t in plain-tool dev-tool; do if command -v $t > /dev/null; then echo $t: visible; else echo $t: absent; fi; done" ]
  > EOF
  $ mktool() {
  > mkpkg $1 <<EOF
  > build: [ "sh" "-c" "echo '#!/bin/sh' > $1; chmod +x $1; echo 'bin: [ \"$1\" ]' > $1.install" ]
  > EOF
  > }
  $ mktool plain-tool
  $ mktool dev-tool
  $ mkpkg b 0.0.1
  $ mkpkg b 0.0.2

  $ write_project() {
  > cat > dune-project <<EOF
  > (lang dune 3.26)
  > (package (name main) (allow_empty) (depends consumer ${2:-}))
  > (package (name ws) (allow_empty) $1)
  > EOF
  > }

  $ write_workspace() {
  > cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (lock_dir (repositories mock) $1)
  > (repository (name mock) (url "$(default_repo_path)"))
  > EOF
  > }

  $ write_lockdir_consumer_rule

  $ lock_and_build() {
  >   rm -rf _build &&
  >   dune pkg lock &&
  >   dune pkg validate-lockdir &&
  >   dune build out 2>&1
  > }

A dependency of the workspace package comes with it. A dependency for its
tests is locked, but doesn't:

  $ write_workspace "(qualifiers with-test)"
  $ write_project "(depends plain-tool (dev-tool :with-test))"
  $ lock_and_build
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  - dev-tool.0.0.1
  - plain-tool.0.0.1
  plain-tool: visible
  dev-tool: absent

The same for optional dependencies, here locked for another package:

  $ write_project "(depopts plain-tool (dev-tool :with-test))" "plain-tool dev-tool"
  $ lock_and_build
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  - dev-tool.0.0.1
  - plain-tool.0.0.1
  plain-tool: visible
  dev-tool: absent

Following consumer's dependency on ws must not revalidate ws without tests:

  $ write_project "(depends (b (= :with-test false)))"
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  $ dune pkg validate-lockdir
  Lockdir dune.lock does not contain a solution for local packages:
  File "dune-project", line 3, characters 0-68:
  Error: The dependencies of local package "ws" could not be satisfied from the
  lockdir when the solver variable 'with_test' is set to 'false':
  Package "b" is missing
  Error: Some lockdirs do not contain solutions for local packages:
  - dune.lock
  [1]

The workspace package needs "b" only when "with-doc" is unset, and the lockdir
is solved with "with-doc" set. The lockdir has no "b" and none is needed:

  $ write_workspace "(qualifiers with-doc)"
  $ write_project "(depends (b (= :with-doc false)))"
  $ lock_and_build
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  plain-tool: absent
  dev-tool: absent

The workspace package accepts a version of "b" only available with
"with-dev-setup", which the default qualifiers set. The locked package gets
the workspace package together with the locked version of "b":

  $ write_workspace ""
  $ write_project "(depends (b (or (= 0.0.1) (and :with-dev-setup (= 0.0.2)))))"
  $ lock_and_build
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - b.0.0.2
  - consumer.0.0.1
  plain-tool: absent
  dev-tool: absent

The workspace package depends on a second workspace package, whose
dependencies are followed in the same way:

  $ write_workspace "(qualifiers with-doc)"
  $ write_project "(depends ws2)"
  $ cat >> dune-project <<EOF
  > (package
  >  (name ws2)
  >  (allow_empty)
  >  (depends plain-tool (dev-tool :with-doc) (b (= :with-doc false))))
  > EOF
  $ lock_and_build
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  - dev-tool.0.0.1
  - plain-tool.0.0.1
  plain-tool: visible
  dev-tool: absent

The locked package is built by dune and uses a library of a package built by
its recipe. It doesn't depend on that package itself: the workspace package
does, so the library is found through the workspace package.

  $ mkpkg o <<'EOF'
  > build: [ "sh" "-c" "touch META; echo 'lib: [ \"META\" ]' > o.install" ]
  > EOF
  $ mkdir _consumer
  $ cat > _consumer/dune-project <<EOF
  > (lang dune 3.26)
  > (package (name consumer) (depends ws))
  > EOF
  $ echo '(library (public_name consumer) (libraries ws o))' > _consumer/dune
  $ echo 'let x = Ws.x' > _consumer/consumer.ml
  $ mkpkg consumer <<EOF
  > depends: [ "ws" ]
  > build: [ "dune" "build" "-p" name ]
  > url { src: "file://$PWD/_consumer" }
  > EOF
  $ mkdir ws
  $ echo '(library (public_name ws))' > ws/dune
  $ echo 'let x = 1' > ws/ws.ml

  $ write_project "(depends o (b (= :with-doc false)))"
  $ lock_and_build
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - consumer.0.0.1
  - o.0.0.1
