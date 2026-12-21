A locked opaque package that depends on a workspace package installs a
library. Listing the libraries of the workspace's scopes (@doc-new, describe
workspace) must not close a cycle through the workspace package.

  $ make_dune_project_with_package 3.26 myws

  $ mkdir src
  $ echo '(library (public_name myws))' > src/dune
  $ echo 'let x = 1' > src/myws.ml

  $ make_lockdir
  $ make_lockpkg mylock <<EOF
  > (version 0.0.1)
  > (depends myws)
  > (build
  >  (progn
  >   (run echo "building mylock")
  >   (write-file META "")
  >   (write-file mylock.install "lib: [ \"META\" ]")))
  > EOF

Neither builds it:

  $ dune describe workspace >/dev/null

  $ dune build @doc-new
