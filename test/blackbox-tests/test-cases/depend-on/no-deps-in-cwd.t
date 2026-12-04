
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
  $ dune build @actions-root-dep 2>&1
  Error: _build/.actions is an internal directory reserved by Dune.
  -> required by alias actions-root-dep in dune:1
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias actions-digest-dep)
  >  (deps %{workspace_root}/_build/.actions/default/0123456789abcdef0123456789abcdef)
  >  (action (echo ok)))
  > EOF
  $ dune build @actions-digest-dep 2>&1
  Error: _build/.actions/default is an internal directory reserved by Dune.
  -> required by alias actions-digest-dep in dune:1
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias actions-invalid-ctx-dep)
  >  (deps %{workspace_root}/_build/.actions/.bad/foo)
  >  (action (echo ok)))
  > EOF
  $ dune build @actions-invalid-ctx-dep 2>&1
  Error: No rule found for _build/.actions/.bad/foo
  -> required by alias actions-invalid-ctx-dep in dune:1
  [1]

Depending on the build root itself should report a user error rather than
crashing in Load_rules.get_rule_internal:

  $ cat >dune <<EOF
  > (rule
  >  (alias build-root-dep)
  >  (deps %{workspace_root}/_build)
  >  (action (echo ok)))
  > EOF
  $ dune build @build-root-dep 2>&1
  Error: No rule found for _build
  -> required by alias build-root-dep in dune:1
  [1]

Depending on paths under _build/install or _build/_private with an invalid or
non-existent sub-context should report a user error instead of raising an
internal error:

  $ cat >dune <<EOF
  > (rule
  >  (alias install-invalid-ctx-dep)
  >  (deps %{workspace_root}/_build/install/.bad/foo)
  >  (action (echo ok)))
  > EOF
  $ dune build @install-invalid-ctx-dep 2>&1 | sed '/^Raised at /,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Invalid Context_name.t", { s = ".bad" })
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias install-unknown-ctx-dep)
  >  (deps %{workspace_root}/_build/install/nonexistent/foo)
  >  (action (echo ok)))
  > EOF
  $ dune build @install-unknown-ctx-dep 2>&1 | sed '/^Raised at /,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[gen_rules] did not specify rules for the context",
     { context_name = "install" })
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias private-invalid-ctx-dep)
  >  (deps %{workspace_root}/_build/_private/.bad/foo)
  >  (action (echo ok)))
  > EOF
  $ dune build @private-invalid-ctx-dep 2>&1 | sed '/^Raised at /,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[gen_rules] did not specify rules for the context",
     { context_name = "_private" })
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias private-unknown-ctx-dep)
  >  (deps %{workspace_root}/_build/_private/nonexistent/foo)
  >  (action (echo ok)))
  > EOF
  $ dune build @private-unknown-ctx-dep 2>&1 | sed '/^Raised at /,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[gen_rules] did not specify rules for the context",
     { context_name = "_private" })
  [1]

Globbing or depending on paths under an invalid build directory (_build/.foo)
or a non-existent build context should report a user error instead of silently
returning empty results:

  $ cat >dune <<EOF
  > (rule
  >  (alias glob-invalid-dir)
  >  (deps (glob_files ../.foo/*))
  >  (action (echo ok)))
  > EOF
  $ dune build @glob-invalid-dir 2>&1
  ok

  $ cat >dune <<EOF
  > (rule
  >  (alias glob-nonexistent-ctx)
  >  (deps (glob_files ../nonexistent/*))
  >  (action (echo ok)))
  > EOF
  $ dune build @glob-nonexistent-ctx 2>&1
  ok

  $ cat >dune <<EOF
  > (rule
  >  (alias invalid-dir-dep)
  >  (deps %{workspace_root}/_build/.foo/bar)
  >  (action (echo ok)))
  > EOF
  $ dune build @invalid-dir-dep 2>&1
  Error: No rule found for _build/.foo/bar
  -> required by alias invalid-dir-dep in dune:1
  [1]

  $ dune describe targets --context nonexistent 2>&1
  
