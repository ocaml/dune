Reproduce #19283: a change is missed by one of two rules that name the same file
differently.

Watch two files, one inside the workspace and one outside. For each file,
one rule depends on its relative path and another on its absolute path.

  $ mkdir workspace _external
  $ external=$PWD/_external/x
  $ cd workspace
  $ echo external-v1 > ../_external/x
  $ make_dune_project 3.0
  $ echo v1 > x

  $ cat > dune <<EOF
  > (rule
  >  (target by-name)
  >  (deps x)
  >  (action (with-stdout-to %{target} (cat x))))
  > (rule
  >  (target by-absolute-path)
  >  (deps $PWD/x)
  >  (action (with-stdout-to %{target} (cat $PWD/x))))
  > (rule
  >  (target outside-relative)
  >  (deps ../_external/x)
  >  (action (with-stdout-to %{target} (cat %{deps}))))
  > (rule
  >  (target outside-absolute)
  >  (deps "$external")
  >  (action (with-stdout-to %{target} (cat %{deps}))))
  > EOF

  $ start_dune

  $ build by-name by-absolute-path outside-relative outside-absolute
  Success
  $ cat _build/default/by-name _build/default/by-absolute-path
  v1
  v1
  $ cat _build/default/outside-relative _build/default/outside-absolute
  external-v1
  external-v1

  $ echo v2 > x
  $ with_timeout dune rpc flush-file-watcher --wait

The rule that depends on [x] by name is not rerun: it still sees the old
contents.

  $ build by-name by-absolute-path
  Success
  $ cat _build/default/by-name _build/default/by-absolute-path
  v1
  v2

The same bug occurs outside the workspace: only the rule using the absolute
path sees the new contents.

  $ echo external-v2 > ../_external/x
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build outside-relative outside-absolute
  Success
  $ cat _build/default/outside-relative _build/default/outside-absolute
  external-v1
  external-v2

  $ stop_dune_quiet
