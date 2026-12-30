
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

A submodule can be in a repository without an entry in .gitmodules. Like git
clone --recurse-submodules, we leave such a submodule out, whether its commit
is unfetched or already in the revision store:

  $ git -C $SOMEOTHERREPO commit --allow-empty -m _ --quiet
  $ git -C $SOMEREPO submodule add --quiet $SOMEOTHERREPO undefined
  $ git -C $SOMEREPO submodule add --quiet $SOMEOTHERREPO undefined_fetched
  $ git -C $SOMEREPO/undefined_fetched checkout --quiet HEAD~1
  $ git -C $SOMEREPO add undefined_fetched
  $ git -C $SOMEREPO config -f .gitmodules --remove-section submodule.undefined
  $ git -C $SOMEREPO config -f .gitmodules --remove-section submodule.undefined_fetched
  $ git -C $SOMEREPO commit -am _ --quiet

  $ cd ..
  $ mkdir bar && cd bar
  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (source (fetch (url "git+file://$SOMEREPO")))
  > (build
  >  (progn
  >   (run cat foo)
  >   (run cat mysubmodule/bar)
  >   (run ls -A undefined)
  >   (run ls -A undefined_fetched)))
  > EOF

  $ build_pkg test
  hello
  world

The entry of a removed submodule can stay in .gitmodules. Like git, we ignore
such an entry without trying to fetch its URL:

  $ git -C $SOMEREPO rm --quiet undefined undefined_fetched 2>/dev/null
  $ git -C $SOMEREPO config -f .gitmodules submodule.removed.path removed
  $ git -C $SOMEREPO config -f .gitmodules submodule.removed.url file://$SOMEOTHERREPO-nonexistent
  $ git -C $SOMEREPO commit -am _ --quiet

  $ cd ..
  $ mkdir baz && cd baz
  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (source (fetch (url "git+file://$SOMEREPO")))
  > (build
  >  (progn
  >   (run cat foo)
  >   (run cat mysubmodule/bar)
  >   (run test ! -e removed)))
  > EOF

  $ build_pkg test
  hello
  world
