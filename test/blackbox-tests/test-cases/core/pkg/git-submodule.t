
When we fetch a package source we should also fetch any submodules. Since we
will use the file protocol for git submodules we will need to explicitly enable
it as it is disabled for security purposes.

  $ export GIT_ALLOW_PROTOCOL=file

This repository will be a submodule in our main repository.
  $ mkdir someotherrepo
  $ cd someotherrepo
  $ git init --quiet
  $ echo "world" > bar
  $ git add bar
  $ git commit -am _ --quiet
  $ cd ..
  $ SOMEOTHERREPO=$PWD/someotherrepo

We create a repository for the package that we wish to build that has
someotherrepo as a submodule.
  $ mkdir somerepo
  $ cd somerepo
  $ git init --quiet
  $ echo "hello" > foo
  $ git submodule add --quiet $SOMEOTHERREPO mysubmodule
  $ git add foo mysubmodule .gitmodules
  $ git commit -am _ --quiet
  $ cd ..
  $ SOMEREPO=$PWD/somerepo

  $ mkdir foo && cd foo
  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (source (fetch (url "git+file://$SOMEREPO")))
  > (build (progn (run cat foo) (run cat mysubmodule/bar)))
  > EOF

Building this package should pull in both repositories:

  $ build_pkg test
  hello
  world

It should act exactly like:

  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (source (fetch (url "git+file://$SOMEREPO")))
  > (build 
  >  (progn
  >   (run cp -r $SOMEOTHERREPO/bar mysubmodule)
  >   (run cat foo)
  >   (run cat mysubmodule/bar)))
  > EOF

  $ build_pkg test
  hello
  world

A submodule can be in a repository without an entry in .gitmodules. git clone
--recurse-submodules leaves such a submodule out, but we crash. The submodule
is at a new commit, one that we did not fetch above:

  $ git -C $SOMEOTHERREPO commit --allow-empty -m _ --quiet
  $ git -C $SOMEREPO submodule add --quiet $SOMEOTHERREPO undefined
  $ git -C $SOMEREPO config -f .gitmodules --remove-section submodule.undefined
  $ git -C $SOMEREPO commit -am _ --quiet

  $ cd ..
  $ mkdir bar && cd bar
  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (source (fetch (url "git+file://$SOMEREPO")))
  > (build (progn (run cat foo) (run cat mysubmodule/bar)))
  > EOF

  $ build_pkg test 2>&1 | awk '/Internal error/,/git returned/'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("git returned non-zero exit code",
  [1]

The entry of a removed submodule can stay in .gitmodules. Git ignores such an
entry, but we fail on it:

  $ git -C $SOMEREPO config -f .gitmodules submodule.removed.path removed
  $ git -C $SOMEREPO config -f .gitmodules submodule.removed.url $SOMEOTHERREPO
  $ git -C $SOMEREPO commit -am _ --quiet

  $ cd ..
  $ mkdir baz && cd baz
  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (source (fetch (url "git+file://$SOMEREPO")))
  > (build (progn (run cat foo) (run cat mysubmodule/bar)))
  > EOF

  $ build_pkg test 2>&1 | dune_cmd subst 'characters \d+-\d+:' 'characters start-eol:' | dune_cmd delete '\^+'
  File "dune.lock/test.pkg", line 2, characters start-eol:
  2 | (source (fetch (url "git+file://$TESTCASE_ROOT/somerepo")))
  Error: Submodule definition
  $TESTCASE_ROOT/someotherrepo
  references non-existing path removed in repo
  Hint: Make sure the submodule is initialized and committed in the source
  repository
  [1]
