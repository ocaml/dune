Test when `dune build @doc` uses the odoc that dune locks, rather than the one
in PATH.

  $ mkrepo
  $ make_mock_odoc_package
  $ mk_ocaml 5.2.0
  $ setup_odoc_workspace

  $ cat > dune-project <<EOF
  > (lang dune 3.16)
  > (package
  >  (name foo)
  >  (depends
  >    (ocaml (= 5.2.0))))
  > EOF

  $ cat > dune <<EOF
  > (library
  >  (public_name foo))
  > EOF

  $ cat > foo.ml <<EOF
  > let hello () = print_endline "hi"
  > EOF

  $ cat > foo.mli <<EOF
  > (** A greeting. *)
  > val hello : unit -> unit
  > EOF

  $ dune build

Helper that returns any file dependencies of @doc whose path lives under the
dev-tool tree. Its presence in the rule deps means dune resolved odoc to the
locked binary; its absence means dune fell back to a PATH lookup (which can
itself surface in the rule deps as an absolute system path, hence the narrow
filter on the dev-tool subtree):

  $ dev_tool_odoc_deps() {
  >   dune rules --deps --format=json @doc 2>/dev/null \
  >     | jq '[.. | objects | select(.File != null) | .File[1] | select(test("\\.dev-tool/odoc/"))] | unique'
  > }

With package management enabled, it uses the locked odoc without requiring
DUNE_CONFIG__LOCK_DEV_TOOL=enabled or a prior `dune tools install odoc`:

  $ dev_tool_odoc_deps
  [
    "_build/_private/default/.dev-tool/odoc/odoc/target/bin/odoc"
  ]

Without package management, installing odoc does not make @doc use it:

  $ disable_pkg
  $ dune tools install odoc
  $ dev_tool_odoc_deps
  []

DUNE_CONFIG__LOCK_DEV_TOOL=enabled does:

  $ DUNE_CONFIG__LOCK_DEV_TOOL=enabled dev_tool_odoc_deps
  [
    "_build/_private/default/.dev-tool/odoc/odoc/target/bin/odoc"
  ]
