A lock-dir package depends on a workspace library and its build
action inspects [OCAMLPATH].

  $ make_workspace_lib_package

The lock dir contains one package "consumer" whose build action
writes [OCAMLPATH] to a file and installs it. The intent is that the
file should later be inspectable to confirm the workspace install
layout was prepended.

  $ make_lockdir
  $ make_lockpkg consumer <<EOF
  > (version 0.0.1)
  > (depends workspace-lib)
  > (build
  >  (system "echo \$OCAMLPATH > ocamlpath.txt"))
  > (install
  >  (system "mkdir -p %{lib}/consumer && cp ocamlpath.txt %{lib}/consumer/"))
  > EOF

A rule depends on the lock-dir package:

  $ write_lockdir_consumer_rule

Lock-dir validation recognises workspace packages and prepends the workspace
install layout to OCAMLPATH:

  $ dune build out 2>&1
  $ cut -d: -f1 < "$(get_build_pkg_dir consumer)/_install/lib/consumer/ocamlpath.txt" | censor
  $PWD/_build/_private/default/.packages/$DIGEST/lib
