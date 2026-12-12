A rule can reserve more than one job slot with the (job_slots ...) field. Dune
runs the command in the field with the total number of job slots in DUNE_JOBS.
The command prints the number of slots that the rule reserves. The action sees
this number in DUNE_JOB_SLOTS.

The field is available since dune 3.26:

  $ make_dune_project 3.25

  $ cat >dune <<'EOF'
  > (rule
  >  (target half)
  >  (job_slots (bash "echo $((DUNE_JOBS / 2))"))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > EOF

  $ dune build ./half
  File "dune", line 3, characters 1-45:
  3 |  (job_slots (bash "echo $((DUNE_JOBS / 2))"))
       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: 'job_slots' is only available since version 3.26 of the dune language.
  Please update your dune-project file to have (lang dune 3.26).
  [1]

The experimental extension also requires dune 3.26:

  $ echo '(using job_slots 0.1)' >> dune-project
  $ dune build ./half
  File "dune-project", line 2, characters 17-20:
  2 | (using job_slots 0.1)
                       ^^^
  Error: Version 0.1 of job slot reservation extension is not supported until
  version 3.26 of the dune language.
  There are no supported versions of this extension in version 3.25 of the dune
  language.
  Supported versions in newer versions of the dune language:
  - 0.1
  Hint: The first version of this extension is 0.1 and is available since (lang
  dune 3.26).
  [1]

Both forms require an explicit opt-in to the experimental extension:

  $ make_dune_project 3.26
  $ dune build -j 4 ./half
  File "dune", line 3, characters 1-45:
  3 |  (job_slots (bash "echo $((DUNE_JOBS / 2))"))
       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: 'job_slots' is available only when job_slots is enabled in the
  dune-project or workspace file. You must enable it using (using job_slots
  0.1) in the file.
  Note however that job_slots is experimental and might change without notice
  in the future.
  [1]

  $ cat >dune <<'EOF'
  > (rule
  >  (target half)
  >  (job_slots (action (echo 2)))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > EOF
  $ dune build ./half
  File "dune", line 3, characters 1-30:
  3 |  (job_slots (action (echo 2)))
       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: 'job_slots' is available only when job_slots is enabled in the
  dune-project or workspace file. You must enable it using (using job_slots
  0.1) in the file.
  Note however that job_slots is experimental and might change without notice
  in the future.
  [1]

Unsupported extension versions are rejected:

  $ echo '(using job_slots 0.2)' >> dune-project
  $ dune build ./half
  File "dune-project", line 2, characters 17-20:
  2 | (using job_slots 0.2)
                       ^^^
  Error: Version 0.2 of job slot reservation extension is not supported.
  Supported versions of this extension in version 3.26 of the dune language:
  - 0.1
  [1]

  $ make_dune_project 3.26
  $ echo '(using job_slots 0.1)' >> dune-project

A rule without the field uses one slot. Dune caps positive requests at the total
number of job slots:

  $ cat >dune <<'EOF'
  > (rule
  >  (target default)
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > (rule
  >  (target half)
  >  (job_slots (bash "echo $((DUNE_JOBS / 2))"))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > (rule
  >  (target run)
  >  (job_slots (run echo 3))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > (rule
  >  (target too-many)
  >  (job_slots (bash "echo 100"))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > EOF

  $ dune build -j 4 ./default ./half ./run ./too-many
  $ cat _build/default/default _build/default/half _build/default/run \
  >   _build/default/too-many
  1
  2
  3
  4

Process start events report the granted slots, including the one slot used by
commands that compute job slots:

  $ dune trace cat | jq -sr '
  >   [.[] | select(.cat == "process" and .name == "start")
  >    | .args | select(.target_files != null)
  >    | {target: (.target_files[0] |
  >        if contains("/.actions/") then "job_slots probe"
  >        else split("/") | last end), job_slots}]
  >   | group_by(.target)[]
  >   | "\(.[0].target): \(map(.job_slots) | sort)"'
  default: [1]
  half: [2]
  job_slots probe: [1,1,1]
  run: [3]
  too-many: [4]

A change of the total number of job slots does not re-run the rule or the
job_slots command:

  $ dune build -j 8 ./half
  $ dune trace cat | jq -s '
  >   [.[] | select(.cat == "process" and .name == "start"
  >                 and .args.target_files != null)] | length'
  0
  $ cat _build/default/half
  2

A change of the job_slots command does not re-run the rule or the job_slots
command:

  $ cat >dune <<'EOF'
  > (rule
  >  (target half)
  >  (job_slots (bash "exit 1"))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > EOF

  $ dune build -j 4 ./half
  $ cat _build/default/half
  2

Changing the job_slots command to one that resolves a program should not add
dependencies to the rule or trigger a rebuild:

  $ cat >dune <<'EOF'
  > (rule
  >  (target half)
  >  (job_slots (run sh -c "echo 'job_slots ran' >&2; echo 1"))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > EOF

  $ dune build -j 4 ./half
  $ cat _build/default/half
  2

When the rule needs to run again, the probe uses the new job limit and any
updated job_slots command:

  $ cat >dune <<'EOF'
  > (rule
  >  (target refresh)
  >  (deps input)
  >  (job_slots (bash "echo $DUNE_JOBS"))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > EOF
  $ echo first > input
  $ dune build -j 2 refresh
  $ cat _build/default/refresh
  2
  $ echo second > input
  $ dune build -j 3 refresh
  $ cat _build/default/refresh
  3

  $ cat >dune <<'EOF'
  > (rule
  >  (target refresh)
  >  (deps input)
  >  (job_slots (bash "echo 'refresh probe ran' >&2; echo 1"))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > EOF
  $ dune build -j 3 refresh
  $ cat _build/default/refresh
  3
  $ echo third > input
  $ dune build -j 3 refresh
  refresh probe ran
  $ cat _build/default/refresh
  1

Rebuilding again with the same job limit reuses the cached probe result, while
changing -j (DUNE_JOBS) re-runs the probe:

  $ echo fourth > input
  $ dune build -j 3 refresh
  $ cat _build/default/refresh
  1
  $ echo fifth > input
  $ dune build -j 4 refresh
  refresh probe ran
  $ cat _build/default/refresh
  1

Alias rules also ignore changes to job_slots until the rule needs to run again:

  $ echo first > alias-input
  $ cat >dune <<'EOF'
  > (rule
  >  (alias slot-alias)
  >  (deps alias-input)
  >  (job_slots (bash "echo 'alias probe ran' >&2; echo $DUNE_JOBS"))
  >  (action (bash "echo \"alias action: $DUNE_JOB_SLOTS\"")))
  > EOF
  $ dune build -j 2 @slot-alias
  alias probe ran
  alias action: 2

  $ cat >dune <<'EOF'
  > (rule
  >  (alias slot-alias)
  >  (deps alias-input)
  >  (job_slots (bash "exit 1"))
  >  (action (bash "echo \"alias action: $DUNE_JOB_SLOTS\"")))
  > EOF
  $ dune build -j 2 @slot-alias

  $ cat >dune <<'EOF'
  > (rule
  >  (alias slot-alias)
  >  (deps alias-input)
  >  (job_slots (run sh -c "echo 'alias probe ran' >&2; echo 1"))
  >  (action (bash "echo \"alias action: $DUNE_JOB_SLOTS\"")))
  > EOF

  $ dune build -j 2 @slot-alias

  $ echo second > alias-input
  $ dune build -j 2 @slot-alias
  alias probe ran
  alias action: 1

The command must print a positive integer. Non-integers, zero, and negative
values are rejected before the rule's action runs:

  $ write_slot_rule() {
  >   cat >dune <<EOF
  > (rule
  >  (target bad)
  >  (job_slots (echo $1))
  >  (action (with-stdout-to %{target} (bash "echo \$DUNE_JOB_SLOTS"))))
  > EOF
  > }

  $ write_slot_rule foo
  $ dune build -j 4 ./bad
  File "dune", line 3, characters 12-22:
  3 |  (job_slots (echo foo))
                  ^^^^^^^^^^
  Error: The job_slots command must print a positive integer, but it printed
  "foo".
  [1]

  $ write_slot_rule 0
  $ dune build -j 4 ./bad
  File "dune", line 3, characters 12-20:
  3 |  (job_slots (echo 0))
                  ^^^^^^^^
  Error: The job_slots command must print a positive integer, but it printed
  "0".
  [1]

  $ write_slot_rule -3
  $ dune build -j 4 ./bad
  File "dune", line 3, characters 12-21:
  3 |  (job_slots (echo -3))
                  ^^^^^^^^^
  Error: The job_slots command must print a positive integer, but it printed
  "-3".
  [1]
  $ test ! -e _build/default/bad

One slot is accepted:

  $ write_slot_rule 1
  $ dune build -j 4 ./bad
  $ cat _build/default/bad
  1

Two rules that each reserve half of the job slots run at the same time. Each
action waits until the other action starts. The actions share a directory
outside of the sandbox, so we disable landlock:

  $ export DUNE_CONFIG__LANDLOCK=disabled
  $ export SYNC=$PWD/sync
  $ mkdir sync

  $ cat >dune <<'EOF'
  > (rule
  >  (alias both)
  >  (job_slots (bash "echo $((DUNE_JOBS / 2))"))
  >  (action
  >   (bash
  >    "touch $SYNC/a; for i in $(seq 100); do if [ -e $SYNC/b ]; then echo a met b; exit 0; fi; sleep 0.1; done; echo a timeout")))
  > (rule
  >  (alias both)
  >  (job_slots (bash "echo $((DUNE_JOBS / 2))"))
  >  (action
  >   (bash
  >    "touch $SYNC/b; for i in $(seq 100); do if [ -e $SYNC/a ]; then echo b met a; exit 0; fi; sleep 0.1; done; echo b timeout")))
  > EOF

  $ dune build -j 4 @both 2>&1 | sort
  a met b
  b met a

A job can start with its full weight as long as at least one slot is free.
The light job holds one slot while waiting for the heavy job to start. The
heavy job requests two slots, and its slot calculation waits for the light
job to start first. Requesting all slots does not guarantee exclusivity:

  $ cat >dune <<'EOF'
  > (rule
  >  (alias overcommit)
  >  (job_slots
  >   (bash
  >    "for i in $(seq 100); do
  >       if [ -e $SYNC/light ]; then echo $DUNE_JOBS; exit 0; fi
  >       sleep 0.1
  >     done
  >     echo light did not start >&2; exit 1"))
  >  (action (bash "touch $SYNC/heavy; echo heavy: $DUNE_JOB_SLOTS")))
  > (rule
  >  (alias overcommit)
  >  (action
  >   (bash
  >    "touch $SYNC/light
  >     for i in $(seq 100); do
  >       if [ -e $SYNC/heavy ]; then echo light: $DUNE_JOB_SLOTS; exit 0; fi
  >       sleep 0.1
  >     done
  >     echo light timeout")))
  > EOF

  $ dune build -j 2 @overcommit 2>&1 | sort
  heavy: 2
  light: 1

The slot calculation should have its own working directory without the
rule's inputs. Print its directory to stderr so stdout is still a slot count.

  $ touch rule-input
  $ cat >dune <<'EOF'
  > (rule
  >  (alias sandboxed)
  >  (deps rule-input (sandbox always))
  >  (job_slots
  >   (bash "echo \"job_slots: $(pwd)\" >&2; if test -f rule-input; then echo 'job_slots sees rule-input' >&2; fi; echo 1"))
  >  (action (bash "echo \"action: $(pwd)\"; test -f rule-input")))
  > EOF

  $ dune build @sandboxed > sandboxed.log 2>&1
  $ censor < sandboxed.log
  job_slots: $PWD/_build/.sandbox/$DIGEST1/default
  action: $PWD/_build/.sandbox/$DIGEST2/default

Dune infers dependencies from the job_slots action, builds them, and stages
them in the probe sandbox without exposing the enclosing rule's inputs or
adding them to the enclosing rule's cache key:

  $ echo v1 > rule-input
  $ cat >probe.ml <<'EOF'
  > let () =
  >   if Sys.file_exists "rule-input" then prerr_endline "probe sees rule-input";
  >   print_endline "2"
  > EOF
  $ cat >dune <<'EOF'
  > (executable
  >  (name probe)
  >  (modules probe))
  > (rule
  >  (target from-exe)
  >  (deps rule-input)
  >  (job_slots (run ./probe.exe))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > (rule
  >  (target generated-slots)
  >  (deps slots-src)
  >  (action (copy %{deps} %{target})))
  > (rule
  >  (target from-cat)
  >  (deps rule-input)
  >  (job_slots (cat generated-slots))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > EOF
  $ echo 2 > slots-src
  $ dune build -j 4 ./from-exe ./from-cat
  $ cat _build/default/from-exe _build/default/from-cat
  2
  2

Changing an inferred dependency of job_slots does not rebuild a cached rule:

  $ cat >probe.ml <<'EOF'
  > let () =
  >   if Sys.file_exists "rule-input" then prerr_endline "probe sees rule-input";
  >   print_endline "3"
  > EOF
  $ echo 3 > slots-src
  $ dune build -j 4 ./from-exe ./from-cat
  $ dune trace cat | jq -s '
  >   [.[] | select(.cat == "process" and .name == "start"
  >                 and .args.target_files != null)] | length'
  0
  $ cat _build/default/from-exe _build/default/from-cat
  2
  2

Once the enclosing rule has a cache miss, Dune rebuilds the inferred job_slots
dependencies and uses their updated results:

  $ echo v2 > rule-input
  $ dune build -j 4 ./from-exe ./from-cat
  $ cat _build/default/from-exe _build/default/from-cat
  3
  3

The compound form of job_slots accepts custom dependencies (including named
dependencies) in a deps field alongside an action field:

  $ cat >probe.sh <<'EOF'
  > if [ -e rule-input ]; then
  >   echo "probe sees rule-input" >&2
  > fi
  > cat config
  > EOF
  $ echo 2 > config-src
  $ echo v1 > rule-input
  $ cat >dune <<'EOF'
  > (rule
  >  (target config)
  >  (deps config-src)
  >  (action (copy %{deps} %{target})))
  > (rule
  >  (target compound)
  >  (deps rule-input (sandbox always))
  >  (job_slots
  >   (deps (:script probe.sh) config)
  >   (action (run bash %{script})))
  >  (action
  >   (with-stdout-to %{target}
  >    (bash "if [ -e config ]; then echo 'action sees config' >&2; fi; echo $DUNE_JOB_SLOTS"))))
  > (rule
  >  (target reversed-order)
  >  (deps rule-input)
  >  (job_slots
  >   (action (bash "cat %{cfg}"))
  >   (deps (:cfg config)))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > (rule
  >  (target action-only)
  >  (job_slots
  >   (action (echo 3)))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > (rule
  >  (target using-deps-var)
  >  (job_slots
  >   (deps config)
  >   (action (bash "cat %{deps}")))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > EOF
  $ dune build -j 4 ./compound ./reversed-order ./action-only ./using-deps-var
  $ cat _build/default/compound _build/default/reversed-order \
  >   _build/default/action-only _build/default/using-deps-var
  2
  2
  3
  2

Changing a custom job_slots dependency does not invalidate a cached rule, and
takes effect once the enclosing rule needs to run again:

  $ echo 4 > config-src
  $ dune build -j 4 ./compound ./reversed-order
  $ dune trace cat | jq -s '
  >   [.[] | select(.cat == "process" and .name == "start"
  >                 and .args.target_files != null)] | length'
  0
  $ cat _build/default/compound _build/default/reversed-order
  2
  2

  $ echo v2 > rule-input
  $ dune build -j 4 ./compound ./reversed-order
  $ cat _build/default/compound _build/default/reversed-order
  4
  4

Named dependencies are scoped separately between the rule and job_slots:

  $ cat >dune <<'EOF'
  > (rule
  >  (target bad-scope-1)
  >  (deps (:rule_dep rule-input))
  >  (job_slots (bash "cat %{rule_dep}"))
  >  (action (with-stdout-to %{target} (cat %{rule_dep}))))
  > EOF
  $ dune build ./bad-scope-1
  File "dune", line 4, characters 23-34:
  4 |  (job_slots (bash "cat %{rule_dep}"))
                             ^^^^^^^^^^^
  Error: Unknown variable %{rule_dep}
  [1]

  $ cat >dune <<'EOF'
  > (rule
  >  (target bad-scope-2)
  >  (job_slots
  >   (deps (:slot_dep config-src))
  >   (action (bash "cat %{slot_dep}")))
  >  (action (with-stdout-to %{target} (cat %{slot_dep}))))
  > EOF
  $ dune build ./bad-scope-2
  File "dune", line 6, characters 40-51:
  6 |  (action (with-stdout-to %{target} (cat %{slot_dep}))))
                                              ^^^^^^^^^^^
  Error: Unknown variable %{slot_dep}
  [1]

The compound form requires an action field and reports probe errors at that
action:

  $ cat >dune <<'EOF'
  > (rule
  >  (target missing-action)
  >  (job_slots
  >   (deps config-src))
  >  (action (with-stdout-to %{target} (echo ok))))
  > EOF
  $ dune build ./missing-action
  File "dune", lines 3-4, characters 1-32:
  3 |  (job_slots
  4 |   (deps config-src))
  Error: Field "action" is missing
  [1]

  $ cat >dune <<'EOF'
  > (rule
  >  (target bad-compound)
  >  (job_slots
  >   (deps (:cfg config-src))
  >   (action (echo invalid)))
  >  (action (with-stdout-to %{target} (echo ok))))
  > EOF
  $ dune build ./bad-compound
  File "dune", line 5, characters 10-24:
  5 |   (action (echo invalid)))
                ^^^^^^^^^^^^^^
  Error: The job_slots command must print a positive integer, but it printed
  "invalid".
  [1]

Custom env_var dependencies invalidate the cached probe on rebuilds, while
universe forces the probe to re-run on every rebuild even when -j is unchanged:

  $ echo v1 > rule-input
  $ cat >dune <<'EOF'
  > (rule
  >  (target from-env)
  >  (deps rule-input)
  >  (job_slots
  >   (deps (env_var MY_SLOTS))
  >   (action (bash "echo 'env probe ran' >&2; echo $MY_SLOTS")))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > (rule
  >  (target from-universe)
  >  (deps rule-input)
  >  (job_slots
  >   (deps (universe))
  >   (action (bash "echo 'universe probe ran' >&2; echo 2")))
  >  (action (with-stdout-to %{target} (bash "echo $DUNE_JOB_SLOTS"))))
  > EOF
  $ MY_SLOTS=2 dune build -j 4 ./from-env
  env probe ran
  $ cat _build/default/from-env
  2
  $ dune build -j 4 ./from-universe
  universe probe ran
  $ cat _build/default/from-universe
  2

  $ echo v2 > rule-input
  $ MY_SLOTS=2 dune build -j 4 ./from-env
  $ cat _build/default/from-env
  2
  $ dune build -j 4 ./from-universe
  universe probe ran
  $ cat _build/default/from-universe
  2

  $ echo v3 > rule-input
  $ MY_SLOTS=3 dune build -j 4 ./from-env
  env probe ran
  $ cat _build/default/from-env
  3
