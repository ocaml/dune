Demonstrate that it's not possible to generate the (dirs ..) stanza using the
dune syntax.

  $ make_dune_project 2.7
  $ cat >dune <<EOF
  > (* -*- tuareg -*- *)
  > let () = Jbuild_plugin.V1.send {|(dirs foo)|}
  > EOF
  $ dune build
  File "_build/.dune/default/dune", line 1, characters 0-10:
  1 | (dirs foo)
      ^^^^^^^^^^
  Error: The "dirs" stanza must be visible when Dune scans the source tree.
  [1]

The deprecated ignored_subdirs stanza also affects the source tree.

  $ cat >dune <<EOF
  > (* -*- tuareg -*- *)
  > let () = Jbuild_plugin.V1.send {|(ignored_subdirs foo)|}
  > EOF
  $ dune build
  File "_build/.dune/default/dune", line 1, characters 0-21:
  1 | (ignored_subdirs foo)
      ^^^^^^^^^^^^^^^^^^^^^
  Error: The "ignored_subdirs" stanza must be visible when Dune scans the
  source tree.
  [1]
