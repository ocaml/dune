Test reproducibility check

  $ export DUNE_CACHE_ROOT=$PWD/.cache
  $ cat > config <<EOF
  > (lang dune 3.0)
  > (cache enabled)
  > EOF

  $ dune_build () {
  >   dune build -j1 "$@"
  > }
  $ dune_build_sorted_actions () {
  >   dune_build "$@" > dune-build-output 2>&1 || {
  >     status=$?
  >     cat dune-build-output
  >     return $status
  >   }
  >   if grep -q '^Warning:' dune-build-output; then
  >     sed -n '/^Warning:/,/^action at dune:6/p' dune-build-output | censor
  >   fi
  >   sed -n '/^build /p' dune-build-output | sort
  >   sed '/^Warning:/,/^action at dune:6/d; /^build /d' dune-build-output
  > }

  $ make_dune_project 3.0
  $ cat > dune <<EOF
  > (rule
  >   (deps dep)
  >   (targets reproducible)
  >   (action (progn (echo "build reproducible\n")
  >                  (copy dep reproducible))))
  > (rule
  >   (targets non-reproducible)
  >   (action (no-infer (progn (echo "build non-reproducible\n")
  >                            (copy dep non-reproducible)))))
  > EOF

Both rules read [dep] but only the reproducible rule declares it as a dependency

  $ echo old-content > dep

Build both, which will store the results to the cache

  $ dune_build_sorted_actions --config-file config reproducible non-reproducible
  build non-reproducible
  build reproducible

Update the content and rebuild; only the reproducible rule will rerun

  $ echo new-content > dep
  $ dune_build --config-file config reproducible non-reproducible
  build reproducible

When 'cache-check-probability' is unset, we skip reproducibility check

  $ rm -rf _build
  $ dune build --config-file config reproducible non-reproducible

Note that we didn't rerun the rules, since the results are in the cache

  $ dune_cmd cat _build/default/reproducible
  new-content
  $ dune_cmd cat _build/default/non-reproducible
  old-content

Set 'cache-check-probability' to 0.0, which should also skip the check

  $ cat > config <<EOF
  > (lang dune 3.0)
  > (cache enabled)
  > (cache-check-probability 0.0)
  > EOF
  $ rm -rf _build
  $ dune_build --config-file config reproducible non-reproducible

Set 'cache-check-probability' to 1.0, which should trigger the check

  $ cat > config <<EOF
  > (lang dune 3.0)
  > (cache enabled)
  > (cache-check-probability 1.0)
  > EOF
  $ rm -rf _build
  $ dune_build_sorted_actions --config-file config reproducible non-reproducible
  Warning: cache store error [$DIGEST1]: ((in_cache
  ((non-reproducible $DIGEST2))) (computed
  ((non-reproducible $DIGEST3)))) after executing
  action at dune:6
  build non-reproducible
  build reproducible

Check that the reported digests make sense

  $ dune_cmd cat $DUNE_CACHE_ROOT/db/files/v4/73/7378fb2d7d80dc4468d6558d864f0897
  old-content
  $ if test -f "$DUNE_CACHE_ROOT/db/files/v4/074/074ebdc1c3853f27c68566d8d183032c"; then
  >   dune_cmd cat "$DUNE_CACHE_ROOT/db/files/v4/074/074ebdc1c3853f27c68566d8d183032c"
  > else
  >   echo "computed digest was not stored"
  > fi
  computed digest was not stored

Check that probability values less than zero and greater than one are rejected

  $ cat > config <<EOF
  > (lang dune 3.0)
  > (cache enabled)
  > (cache-check-probability -0.1)
  > EOF
  $ dune_build --config-file config reproducible non-reproducible
  File "$TESTCASE_ROOT/config", line 3, characters 0-30:
  3 | (cache-check-probability -0.1)
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The reproducibility check probability must be in the range [0, 1].
  [1]

  $ cat > config <<EOF
  > (lang dune 3.0)
  > (cache enabled)
  > (cache-check-probability 3.14)
  > EOF
  $ dune_build --config-file config reproducible non-reproducible
  File "$TESTCASE_ROOT/config", line 3, characters 0-30:
  3 | (cache-check-probability 3.14)
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The reproducibility check probability must be in the range [0, 1].
  [1]

Test that the environment variable and the command line flag work too

  $ rm -rf _build
  $ DUNE_CACHE_CHECK_PROBABILITY=-1 dune_build --cache=enabled reproducible non-reproducible
  Error: The reproducibility check probability must be in the range [0, 1].
  [1]

  $ rm -rf _build
  $ DUNE_CACHE_CHECK_PROBABILITY=0.0 dune_build --cache=enabled reproducible non-reproducible

  $ rm -rf _build
  $ DUNE_CACHE_CHECK_PROBABILITY=1.0 dune_build_sorted_actions --cache=enabled reproducible non-reproducible
  Warning: cache store error [$DIGEST1]: ((in_cache
  ((non-reproducible $DIGEST2))) (computed
  ((non-reproducible $DIGEST3)))) after executing
  action at dune:6
  build non-reproducible
  build reproducible

  $ rm -rf _build
  $ DUNE_CACHE_CHECK_PROBABILITY=1.0 dune_build --cache-check-probability=0.0 --cache=enabled reproducible non-reproducible

  $ rm -rf _build
  $ dune_build_sorted_actions --cache=enabled --cache-check-probability=1.0 reproducible non-reproducible
  Warning: cache store error [$DIGEST1]: ((in_cache
  ((non-reproducible $DIGEST2))) (computed
  ((non-reproducible $DIGEST3)))) after executing
  action at dune:6
  build non-reproducible
  build reproducible

  $ dune_build --cache=enabled --cache-check-probability=8 reproducible non-reproducible
  Error: The reproducibility check probability must be in the range [0, 1].
  [1]

Probabilistic reproducibility checks should not reuse a fixed PRNG seed across
runs.

  $ mkdir prng
  $ cat > prng/dune-project <<'EOF'
  > (lang dune 3.0)
  > EOF
  $ for i in $(seq -w 1 25); do
  >   printf '(rule (alias runall) (target t%s) (action (progn (echo "run t%s\\n") (write-file t%s "%s"))))\n' "$i" "$i" "$i" "$i"
  > done > prng/dune
  $ (cd prng && dune build -j1 --cache=enabled @runall > /dev/null)
  $ (cd prng && rm -rf _build && dune build -j1 --cache=enabled --cache-check-probability=0.5 @runall | sort) > run1
  $ (cd prng && rm -rf _build && dune build -j1 --cache=enabled --cache-check-probability=0.5 @runall | sort) > run2
  $ test -s run1 && test "$(wc -l < run1)" -lt 25 && echo sampled
  sampled
  $ cmp -s run1 run2 && echo same || echo different
  different
