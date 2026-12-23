These tests are run with locks. Mutual exclusion ensures they never overlap:
  $ sync_dir="$(mktemp -d)"
  $ TEST_SYNC_DIR="$sync_dir" dune build --root=. -j 2 @all-tests
  $ rm -rf "$sync_dir"

These tests are run without locks. Rendezvous markers prove they run concurrently:
  $ sync_dir="$(mktemp -d)"
  $ TEST_SYNC_DIR="$sync_dir" dune build --root=. -j 2 @all-tests-nolocks
  $ rm -rf "$sync_dir"

Duplicate lock declarations are harmless; a rule acquires each lock only once.

  $ mkdir duplicate-lock
  $ cat >duplicate-lock/dune <<EOF
  > (rule
  >  (target done)
  >  (locks same same)
  >  (action (write-file done done)))
  > EOF
  $ if $timeout 2 dune build --root=. duplicate-lock/done >/dev/null 2>&1; then
  >   cat _build/default/duplicate-lock/done
  > else
  >   echo timed-out
  > fi
  done
