
  $ make_dune_project 3.0

You can `chdir` into a directory without declaring any dependencies
and dune makes sure that the directory exists inside the sandbox.

  $ mkdir a
  $ echo contents > x
  $ cat >a/dune <<EOF
  > (rule
  >  (alias a)
  >  (deps ../x)
  >  (action (bash "cat ../x")))
  > EOF
  $ dune build @a --sandbox=copy
  contents

  $ cat >dune <<EOF
  > (rule
  >  (alias root)
  >  (deps x)
  >  (action (chdir a (bash "cat ../x"))))
  > EOF
  $ dune build @root --sandbox=copy
  contents

Depending on a path in a non-existent build context from a rule should include
the rule's source location:

  $ cat >dune <<EOF
  > (rule
  >  (target out)
  >  (deps %{workspace_root}/_build/nonexistent/foo)
  >  (action (write-file out ok)))
  > EOF
  $ dune build out 2>&1
  File "dune", lines 1-4, characters 0-99:
  1 | (rule
  2 |  (target out)
  3 |  (deps %{workspace_root}/_build/nonexistent/foo)
  4 |  (action (write-file out ok)))
  Error: Trying to build _build/nonexistent/foo but build context nonexistent
  doesn't exist.
  [1]

Depending on paths inside _build/.actions should report a user error rather
than crashing in Load_rules:

  $ cat >dune <<EOF
  > (rule
  >  (alias actions-root-dep)
  >  (deps %{workspace_root}/_build/.actions/foo)
  >  (action (echo ok)))
  > EOF
  $ dune build @actions-root-dep 2>&1 | grep -E '^(Error:|Internal error!|  \("Called get_dir_triage)'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
    ("Called get_dir_triage on an anonymous action directory",
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias actions-digest-dep)
  >  (deps %{workspace_root}/_build/.actions/default/0123456789abcdef0123456789abcdef)
  >  (action (echo ok)))
  > EOF
  $ dune build @actions-digest-dep 2>&1 | grep -E '^(Error:|Internal error!|  \("Called get_dir_triage)'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
    ("Called get_dir_triage on an anonymous action directory",
  [1]

Depending on the build root itself should report a user error rather than
crashing in Load_rules.get_rule_internal:

  $ cat >dune <<EOF
  > (rule
  >  (alias build-root-dep)
  >  (deps %{workspace_root}/_build)
  >  (action (echo ok)))
  > EOF
  $ dune build @build-root-dep 2>&1 | grep -E '^(Error:|Internal error!|  \("Path\.Local\.parent:exn)'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
    ("Path.Local.parent:exn t is root", { t = "." })
  [1]
