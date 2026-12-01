  $ cat > dune-project <<'EOF'
  > (lang dune 3.20)
  > EOF
  $ mkdir sub
  $ cat > sub/dune <<'EOF'
  > (rule
  >  (target a)
  >  (action (write-file %{target} a)))
  > (rule
  >  (target b)
  >  (action (write-file %{target} b)))
  > EOF

Warm the workspace-local rule cache.

  $ dune build sub/a sub/b

A null build does not try to create the common target directory when both
rules hit the workspace-local cache.

  $ strace -e trace=mkdir,mkdirat -o trace dune build sub/a sub/b
  $ grep -c 'mkdir.*"_build/default/sub"' trace || true
  0

A redirection should be closed when the first command in a sequence fails.
Trace just the Dune process: it owns the descriptor shared by the sequence.

  $ cat > dune <<'EOF'
  > (rule
  >  (deps (sandbox none))
  >  (action
  >   (with-stdout-to leaked.txt
  >    (progn (system "printf partial; exit 1") (echo unreachable)))))
  > EOF
  $ strace -y -e trace=openat,close -o io.trace dune build leaked.txt > build.log 2>&1
  [1]
  $ grep -c 'openat(.*"_build/default/leaked.txt"' io.trace
  1

CR: Dune does not close the descriptor after the action fails.

  $ grep -c 'close(.*</.*_build/default/leaked.txt>' io.trace || true
  0

A stdin redirection should be closed when the command fails.

  $ printf 'input\n' > stdin-input.txt
  $ dune build --wait-for-filesystem-clock stdin-input.txt
  $ cat > dune <<'EOF'
  > (rule
  >  (target stdin-leaked)
  >  (deps (sandbox none))
  >  (action
  >   (with-stdin-from stdin-input.txt
  >    (system "exit 1"))))
  > EOF
  $ strace -y -e trace=openat,close -o stdin.trace dune build stdin-leaked > stdin.log 2>&1
  [1]
  $ grep -c 'openat(.*"_build/default/stdin-input.txt"' stdin.trace
  1

CR: Dune does not close the stdin descriptor after the action fails.

  $ grep -c 'close(.*</.*_build/default/stdin-input.txt>' stdin.trace || true
  0

A buffered output channel redirection should be closed when a later step fails.

  $ cat > dune <<'EOF'
  > (rule
  >  (deps (sandbox none))
  >  (action
  >   (with-stdout-to channel-leaked.txt
  >    (progn (echo partial) (run nonexistent-prog)))))
  > EOF
  $ strace -y -e trace=openat,close -o channel.trace dune build channel-leaked.txt > channel.log 2>&1
  [1]
  $ grep -c 'openat(.*"_build/default/channel-leaked.txt"' channel.trace
  1

CR: Dune does not close the buffered channel descriptor after the action fails.

  $ grep -c 'close(.*</.*_build/default/channel-leaked.txt>' channel.trace || true
  0

An unopened output redirection must not be opened or created when the action
fails before using it.

  $ cat > dune <<'EOF'
  > (rule
  >  (deps (sandbox none))
  >  (action
  >   (with-stdout-to untouched.txt
  >    (run nonexistent-prog))))
  > EOF
  $ strace -y -e trace=openat,close -o untouched.trace dune build untouched.txt > untouched.log 2>&1
  [1]
  $ grep -c 'openat(.*"_build/default/untouched.txt"' untouched.trace || true
  0
  $ test ! -e _build/default/untouched.txt

Unopened redirections to or from nonexistent paths must not add secondary open
errors when the action fails before using them.

  $ cat > dune <<'EOF'
  > (rule
  >  (target untouched-missing)
  >  (deps (sandbox none))
  >  (action
  >   (no-infer
  >    (with-stdin-from missing-input.txt
  >     (with-stdout-to missing-dir/untouched.txt
  >      (run nonexistent-prog))))))
  > EOF
  $ strace -y -e trace=openat,close -o missing.trace dune build untouched-missing
  File "dune", line 8, characters 10-26:
  8 |      (run nonexistent-prog))))))
                ^^^^^^^^^^^^^^^^
  Error: Program nonexistent-prog not found in the tree or in PATH
   (context: default)
  [1]
  $ grep -c 'openat(.*"missing-input.txt"' missing.trace || true
  0
  $ grep -c 'openat(.*"missing-dir/untouched.txt"' missing.trace || true
  0

A captured output descriptor created for a process should be closed if opening
stdin fails before spawn.

  $ cat > dune <<'EOF'
  > (rule
  >  (target spawn-stdin-fail)
  >  (action
  >   (no-infer
  >    (with-stdin-from missing-input.txt
  >     (system "true")))))
  > EOF
  $ strace -y -e trace=openat,close -o spawn-stdin.trace dune build spawn-stdin-fail > spawn-stdin.log 2>&1
  [1]
  $ grep -c 'openat(.*dune_.*stdout"' spawn-stdin.trace
  2

CR: Dune does not close the captured output descriptor when opening stdin fails.

  $ grep -c 'close(.*dune_.*stdout>' spawn-stdin.trace
  1

A captured output descriptor should also be closed if spawning the process
fails.

  $ printf '#!/bin/sh\n' > not-executable
  $ chmod 644 not-executable
  $ dune build not-executable
  $ cat > dune <<'EOF'
  > (rule
  >  (target spawn-exec-fail)
  >  (deps ./not-executable)
  >  (action (run ./not-executable)))
  > EOF
  $ strace -y -e trace=openat,close -o spawn-exec.trace dune build spawn-exec-fail > spawn-exec.log 2>&1
  [1]
  $ grep -c 'openat(.*dune_.*stdout"' spawn-exec.trace
  2

CR: Dune does not close the captured output descriptor when spawning fails.

  $ grep -c 'close(.*dune_.*stdout>' spawn-exec.trace
  1

A failed flush should still close the redirected output channel.

  $ make_dune_project 3.26
  $ cat > dune <<'EOF'
  > (rule
  >  (alias flush-error)
  >  (action
  >   (no-infer
  >    (progn
  >     (run ln -s /dev/full sink)
  >     (with-stdout-to sink
  >      (progn (echo hello) (echo world)))))))
  > EOF
  $ strace -y -e trace=openat,close -o flush.trace dune build @flush-error > flush.log 2>&1
  [1]
  $ grep -q '^Error: No space left on device$' flush.log
  $ grep -c 'openat(.*sink.*= [0-9]*</dev/full>' flush.trace
  1

CR: The flush failure prevents close_out from closing the descriptor.

  $ grep -c 'close(.*</dev/full>' flush.trace || true
  0

The action runner should close its duplicate trace descriptor if preparing the
sandbox wrapper fails, before it can spawn a worker.

  $ mkdir no-bwrap
  $ ln -s "$(command -v dune)" no-bwrap/dune
  $ PATH="$PWD/no-bwrap" "$(command -v strace)" -y \
  >   -e trace=fcntl,dup,close -o runner.trace dune build --sandbox-actions \
  >   --trace-file runner-trace.csexp @flush-error > runner.log 2>&1
  [1]
  $ grep -q '^Error: unable to find bwrap in PATH$' runner.log
  $ trace_fd=$(grep -E 'F_DUPFD|^dup' runner.trace \
  >   | sed -n 's/.* = \([0-9]*\)<.*runner-trace.csexp>$/\1/p' || true)

CR: The duplicate is never closed when wrapper setup fails.

  $ if [ -n "$trace_fd" ] && ! grep -q "^close($trace_fd<" runner.trace; then
  >   echo 'trace descriptor leaked'
  > else
  >   echo 'no trace descriptor leak'
  > fi
  trace descriptor leaked
