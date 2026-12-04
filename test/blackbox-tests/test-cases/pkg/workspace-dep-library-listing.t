A locked opaque package that depends on a workspace package installs a
library. Listing the libraries of the workspace's scopes (@doc-new, describe
workspace) must not close a cycle through the workspace package.

  $ make_dune_project_with_package 3.25 myws

  $ mkdir src
  $ cat > src/dune <<EOF
  > (library (public_name myws))
  > EOF
  $ cat > src/myws.ml <<EOF
  > let x = 1
  > EOF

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

describe workspace does not build it:

  $ dune describe workspace >/dev/null

@doc-new builds mylock, without a cycle. The build does not come from the
library listing: odoc_new's findlib paths (Findlib.create and
Context.findlib_paths) cover every locked package. This records current
behaviour; it does not endorse it.

  $ dune build @doc-new
  building mylock
