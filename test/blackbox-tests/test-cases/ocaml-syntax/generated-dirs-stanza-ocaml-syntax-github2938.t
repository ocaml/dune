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
  Error: stanza "dirs" may not appear in (include ..) or be generated with
  OCaml syntax dune files
  [1]

The deprecated ignored_subdirs stanza also affects the source tree.

  $ cat >dune <<EOF
  > (* -*- tuareg -*- *)
  > let () = Jbuild_plugin.V1.send {|(ignored_subdirs foo)|}
  > EOF
  $ dune build
  File "_build/.dune/default/dune", line 1, characters 1-16:
  1 | (ignored_subdirs foo)
       ^^^^^^^^^^^^^^^
  Error: Unknown constructor ignored_subdirs
  Hint: did you mean ignored_sub_dirs?
  [1]
