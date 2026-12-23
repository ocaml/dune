Checks mutual exclusion in a nested test while holding the shared tests lock.

  $ mkdir "$TEST_SYNC_DIR/active"
  $ sleep 0.05
  $ rmdir "$TEST_SYNC_DIR/active"
  $ echo ok
  ok
