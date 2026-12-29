Locking after a fetch into the revision store was interrupted.

Restarting a build kills the running git fetch. Git writes the commit to the
revision store before its tree and files, so they can be missing afterwards.

  $ make_committed_mock_repo_package foo 1.0
  $ add_mock_repo_if_needed "git+file://$PWD/mock-opam-repository"

Create a revision store that has the commit but not its tree:

  $ rev_store="$XDG_CACHE_HOME/dune/git-repo"
  $ commit=$(git -C mock-opam-repository rev-parse HEAD)
  $ make_incomplete_rev_store() {
  > rm -rf "$XDG_CACHE_HOME/dune"
  > mkdir -p "$rev_store"
  > git -C "$rev_store" init --bare --quiet
  > git -C mock-opam-repository cat-file commit $commit \
  > | git -C "$rev_store" hash-object -t commit -w --stdin > /dev/null
  > }
  $ make_incomplete_rev_store
  $ git -C "$rev_store" cat-file -t $commit
  commit
  $ git -C "$rev_store" ls-tree $commit
  fatal: not a tree object
  [128]

Dune should fetch the commit again. Instead it only checks that the commit
exists and fails to read the tree:

  $ solve foo 2>&1 | grep -E 'Error|git returned|exit code|ls-tree'
    ("git returned non-zero exit code",
     { exit code = 128
         [ "ls-tree"
  [1]

The revision store stays broken:

  $ solve foo 2>&1 | grep -E 'Error|git returned|exit code|ls-tree'
    ("git returned non-zero exit code",
     { exit code = 128
         [ "ls-tree"
  [1]

The same when the commit is given by a short hash:

  $ make_incomplete_rev_store
  $ rm dune-workspace
  $ short=$(git -C mock-opam-repository rev-parse --short HEAD)
  $ add_mock_repo_if_needed "git+file://$PWD/mock-opam-repository#$short"
  $ solve foo 2>&1 | grep -E 'Error|git returned|exit code|ls-tree'
    ("git returned non-zero exit code",
     { exit code = 128
         [ "ls-tree"
  [1]
