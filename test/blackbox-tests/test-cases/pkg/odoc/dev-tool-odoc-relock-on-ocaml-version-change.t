Reinstalling odoc after a project compiler change updates the tool's lock.
Building documentation itself does not regenerate the tool lock.

  $ mkrepo
  $ make_mock_odoc_package
  $ mk_ocaml 5.2.0
  $ mk_ocaml 5.1.0

  $ setup_odoc_workspace

  $ make_named_package_project foo 3.16 "(ocaml (= 5.2.0))"

  $ dune build

Initially odoc depends on ocaml-base-compiler.5.2.0 to match the project.
  $ dune tools install odoc
  Solution for _build/.dev-tools.locks/odoc:
  - ocaml-base-compiler.5.2.0
  - ocaml-compiler.5.2.0
  - odoc.0.0.1
  $ grep "version" "${dev_tool_lock_dir}"/ocaml-base-compiler.pkg
  (version 5.2.0)

Change the version of ocaml that the project depends on.
  $ make_named_package_project foo 3.16 "(ocaml (= 5.1.0))"
  $ dune build

The documentation command does not relock odoc.
  $ dune ocaml doc
  hello from fake odoc
  hello from fake odoc
  File "_doc/_html/_unknown_", line 1, characters 0-0:
  Error: Rule failed to produce directory "_doc/_html/odoc.support"
  File "_doc/_odoc_pages/foo/_unknown_", line 1, characters 0-0:
  Error: Rule failed to generate the following targets:
  - _doc/_odoc_pages/foo/page-index.odoc
  [1]

  $ grep "version" "${dev_tool_lock_dir}"/ocaml-base-compiler.pkg
  (version 5.2.0)

Installing odoc again locks it with the new compiler.
  $ dune tools install odoc
  The version of the compiler package ("ocaml-base-compiler") in this project's
  lockdir has changed to 5.1.0 (formerly the compiler version was 5.2.0). The
  dev-tool "odoc" will be re-locked and rebuilt with this version of the
  compiler.
  Solution for _build/.dev-tools.locks/odoc:
  - ocaml-base-compiler.5.1.0
  - ocaml-compiler.5.1.0
  - odoc.0.0.1
  $ grep "version" "${dev_tool_lock_dir}"/ocaml-base-compiler.pkg
  (version 5.1.0)
