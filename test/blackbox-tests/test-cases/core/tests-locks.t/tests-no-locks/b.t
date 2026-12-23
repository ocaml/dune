Rendezvous with tests-no-locks/sub/d.t to prove concurrent execution.

  $ touch "$TEST_SYNC_DIR/b-ready"
  $ i=500
  $ while [ ! -e "$TEST_SYNC_DIR/d-ready" ] && [ "$i" -gt 0 ]; do sleep 0.01; i=$((i - 1)); done
  $ test -e "$TEST_SYNC_DIR/d-ready"
  $ echo concurrent
  concurrent
