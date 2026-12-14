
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
  Error: Trying to load _build/nonexistent but build context nonexistent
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
  Error: _build/.actions/.bad is an internal directory reserved by Dune.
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
  Error: _build is an internal directory reserved by Dune.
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
  $ dune build @install-invalid-ctx-dep 2>&1
  Error: No rule found for .bad/foo (context install)
  -> required by alias install-invalid-ctx-dep in dune:1
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias install-unknown-ctx-dep)
  >  (deps %{workspace_root}/_build/install/nonexistent/foo)
  >  (action (echo ok)))
  > EOF
  $ dune build @install-unknown-ctx-dep 2>&1
  Error: No rule found for nonexistent/foo (context install)
  -> required by alias install-unknown-ctx-dep in dune:1
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias private-invalid-ctx-dep)
  >  (deps %{workspace_root}/_build/_private/.bad/foo)
  >  (action (echo ok)))
  > EOF
  $ dune build @private-invalid-ctx-dep 2>&1
  Error: No rule found for .bad/foo (context _private)
  -> required by alias private-invalid-ctx-dep in dune:1
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias private-unknown-ctx-dep)
  >  (deps %{workspace_root}/_build/_private/nonexistent/foo)
  >  (action (echo ok)))
  > EOF
  $ dune build @private-unknown-ctx-dep 2>&1
  Error: No rule found for nonexistent/foo (context _private)
  -> required by alias private-unknown-ctx-dep in dune:1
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
  Error: _build/.foo is an internal directory reserved by Dune.
  -> required by { dir = In_build_dir ".foo"
     ; predicate = Element (Glob "*")
     ; only_generated_files = false
     }
  -> required by alias glob-invalid-dir in dune:1
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias glob-nonexistent-ctx)
  >  (deps (glob_files ../nonexistent/*))
  >  (action (echo ok)))
  > EOF
  $ dune build @glob-nonexistent-ctx 2>&1
  Error: Trying to load _build/nonexistent but build context nonexistent
  doesn't exist.
  -> required by { dir = In_build_dir "nonexistent"
     ; predicate = Element (Glob "*")
     ; only_generated_files = false
     }
  -> required by alias glob-nonexistent-ctx in dune:1
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias invalid-dir-dep)
  >  (deps %{workspace_root}/_build/.foo/bar)
  >  (action (echo ok)))
  > EOF
  $ dune build @invalid-dir-dep 2>&1
  Error: _build/.foo is an internal directory reserved by Dune.
  -> required by alias invalid-dir-dep in dune:1
  [1]

  $ dune describe targets --context nonexistent 2>&1
  Error: Trying to load _build/nonexistent but build context nonexistent
  doesn't exist.
  [1]

Globbing or depending on files directly in the build root (_build) should
report a reserved-directory error instead of silently matching nothing or
falling through to a generic missing-rule error:

  $ cat >dune <<EOF
  > (rule
  >  (alias glob-build-root)
  >  (deps (glob_files ../*))
  >  (action (echo ok)))
  > EOF
  $ dune build @glob-build-root 2>&1
  Error: _build is an internal directory reserved by Dune.
  -> required by { dir = In_build_dir "."
     ; predicate = Element (Glob "*")
     ; only_generated_files = false
     }
  -> required by alias glob-build-root in dune:1
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias build-root-log-dep)
  >  (deps %{workspace_root}/_build/log)
  >  (action (echo ok)))
  > EOF
  $ dune build @build-root-log-dep 2>&1
  Error: _build/log is an internal directory reserved by Dune.
  -> required by alias build-root-log-dep in dune:1
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (alias build-root-db-dep)
  >  (deps %{workspace_root}/_build/.db)
  >  (action (echo ok)))
  > EOF
  $ dune build @build-root-db-dep 2>&1
  Error: _build/.db is an internal directory reserved by Dune.
  -> required by alias build-root-db-dep in dune:1
  [1]

Building a build context directory directly from the CLI still builds its
default alias:

  $ cat >dune <<EOF
  > (rule
  >  (alias default)
  >  (action (echo built-default)))
  > EOF
  $ dune build _build/default 2>&1
  built-default

Depending directly on a valid build context root should report a missing rule
for the context root rather than blaming _build:

  $ cat >dune <<EOF
  > (rule
  >  (alias context-root-dep)
  >  (deps .)
  >  (action (echo ok)))
  > EOF
  $ dune build @context-root-dep 2>&1
  Error: No rule found for .
  -> required by alias context-root-dep in dune:1
  [1]
