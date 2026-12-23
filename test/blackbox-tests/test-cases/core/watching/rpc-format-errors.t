`dune fmt` forwarded over RPC should report real `@fmt` errors instead of
silently exiting 0, and should not promote unrelated pending diffs.

  $ echo '(lang dune 3.22)' > dune-project
  $ mkdir bin
  $ cat > bin/ocamlformat <<'EOF'
  > #!/bin/sh
  > if [ -n "${FMT_GO:-}" ]; then
  >   touch "$FMT_STARTED"
  >   while [ ! -f "$FMT_GO" ]; do
  >     sleep 0.05
  >   done
  > fi
  > case "$2" in
  >   *bad.ml)
  >     echo "ocamlformat: syntax error in $2" >&2
  >     exit 1
  >     ;;
  >   *)
  >     echo "(* formatted *)"
  >     ;;
  > esac
  > EOF
  $ chmod +x bin/ocamlformat
  $ touch .ocamlformat

1. Real formatter error:

  $ echo 'let x = ' > bad.ml
  $ PATH="$PWD/bin:$PATH" start_dune
  $ dune rpc ping --wait
  Server appears to be responding normally

`dune fmt` reports the formatter error and exits non-zero:

  $ dune fmt
  File "bad.ml", line 1, characters 0-0:
  ocamlformat: syntax error in ./bad.ml
  Error: Build failed with 1 error.
  [1]
  $ stop_dune_quiet

2. Broken `dune` file:

  $ rm -f bad.ml
  $ mkdir broken
  $ cat > broken/dune <<'EOF'
  > (env
  >  (_
  >   (formatting (enabled-with-typo a b c))))
  > EOF
  $ PATH="$PWD/bin:$PATH" start_dune
  $ dune rpc ping --wait
  Server appears to be responding normally

`dune fmt` reports the broken `dune` file and exits non-zero:

  $ dune fmt
  File "broken/dune", line 3, characters 15-32:
  3 |   (formatting (enabled-with-typo a b c))))
                     ^^^^^^^^^^^^^^^^^
  Error: Unknown field "enabled-with-typo"
  Error: Build failed with 1 error.
  [1]
  $ stop_dune_quiet

3. Both a valid formatting diff and a real formatter error:

  $ rm -rf broken
  $ echo 'let ()=()' > good.ml
  $ echo 'let x = ' > bad.ml
  $ PATH="$PWD/bin:$PATH" start_dune
  $ dune rpc ping --wait
  Server appears to be responding normally

`dune fmt` promotes `good.ml`, reports `bad.ml`'s error, and exits non-zero:

  $ dune fmt
  File "bad.ml", line 1, characters 0-0:
  ocamlformat: syntax error in ./bad.ml
  Error: Build failed with 1 error.
  [1]
  $ cat good.ml
  (* formatted *)
  $ stop_dune_quiet

4. Formatting in a subdirectory must not promote unrelated pending diffs from
a concurrent build goal (neither outside `sub/` nor inside `sub/`):

  $ rm -f bad.ml good.ml
  $ echo '(lang dune 3.22)' > dune-workspace
  $ echo 'original' > other.txt
  $ markers="$(mktemp -d)"
  $ cat > dune <<EOF
  > (rule
  >  (alias check-other)
  >  (action
  >   (diff other.txt other.gen)))
  > 
  > (rule
  >  (target other.gen)
  >  (deps
  >   (sandbox none))
  >  (action
  >   (bash "touch '$markers/other.started';
  >          while [ ! -f '$markers/other.go' ]; do sleep 0.05; done;
  >          printf 'stale-promotion\\n' > other.gen")))
  > EOF
  $ mkdir sub
  $ echo 'let ()=()' > sub/good.ml
  $ echo 'sub-original' > sub/other.txt
  $ cat > sub/dune <<EOF
  > (rule
  >  (alias check-other)
  >  (action
  >   (diff other.txt other.gen)))
  > 
  > (rule
  >  (target other.gen)
  >  (deps
  >   (sandbox none))
  >  (action
  >   (bash "touch '$markers/sub-other.started';
  >          while [ ! -f '$markers/other.go' ]; do sleep 0.05; done;
  >          printf 'sub-stale-promotion\\n' > other.gen")))
  > EOF
  $ FMT_STARTED="$markers/fmt.started" FMT_GO="$markers/fmt.go" PATH="$PWD/bin:$PATH" start_dune -j 3
  $ dune rpc build --wait '(alias_rec check-other)' > check.out 2>&1 &
  $ CHECK=$!
  $ wait_for_file_with_timeout "$markers/other.started"
  $ wait_for_file_with_timeout "$markers/sub-other.started"
  $ (cd sub && unset INSIDE_DUNE; dune fmt) > fmt.out 2>&1 &
  $ FMT=$!
  $ wait_for_file_with_timeout "$markers/fmt.started"
  $ touch "$markers/other.go"
  $ wait_for_pid_to_exit_with_timeout "$CHECK" 200
  $ touch "$markers/fmt.go"
  $ wait "$FMT"
  $ cat fmt.out

`dune fmt` in `sub/` promotes only `sub/good.ml`, leaving `other.txt` and
`sub/other.txt` untouched:

  $ cat sub/good.ml
  (* formatted *)
  $ cat other.txt
  original
  $ cat sub/other.txt
  sub-original
  $ stop_dune_quiet

5. Real formatter error while a concurrent build goal has an unrelated pending
diff:

  $ rm -rf sub "$markers"
  $ markers="$(mktemp -d)"
  $ echo 'original' > other.txt
  $ echo 'let x = ' > bad.ml
  $ cat > dune <<EOF
  > (rule
  >  (alias check-other)
  >  (action
  >   (diff other.txt other.gen)))
  > 
  > (rule
  >  (target other.gen)
  >  (deps
  >   (sandbox none))
  >  (action
  >   (bash "touch '$markers/other.started';
  >          while [ ! -f '$markers/other.go' ]; do sleep 0.05; done;
  >          printf 'stale-promotion\\n' > other.gen")))
  > EOF
  $ FMT_STARTED="$markers/fmt.started" FMT_GO="$markers/fmt.go" PATH="$PWD/bin:$PATH" start_dune -j 2
  $ dune rpc build --wait '(alias check-other)' > check.out 2>&1 &
  $ CHECK=$!
  $ wait_for_file_with_timeout "$markers/other.started"
  $ dune fmt > fmt.out 2>&1 &
  $ FMT=$!
  $ wait_for_file_with_timeout "$markers/fmt.started"
  $ touch "$markers/other.go"
  $ wait_for_pid_to_exit_with_timeout "$CHECK" 200
  $ touch "$markers/fmt.go"
  $ wait "$FMT"
  [1]
  $ cat fmt.out
  File "bad.ml", line 1, characters 0-0:
  ocamlformat: syntax error in ./bad.ml
  Error: Build failed with 1 error.

`dune fmt` reports the formatter error, exits non-zero, and leaves `other.txt`
untouched:

  $ cat other.txt
  original
  $ stop_dune_quiet

6. Formatting cleanly in a subdirectory while a concurrent sticky watch goal
fails with an unrelated error:

  $ rm -rf "$markers" bad.ml other.txt
  $ cat > dune <<'EOF'
  > (rule
  >  (alias broken-sticky)
  >  (action
  >   (bash "echo sticky-error >&2; exit 1")))
  > EOF
  $ mkdir sub
  $ echo 'let ()=()' > sub/good.ml
  $ PATH="$PWD/bin:$PATH" dune build --watch -j 1 '(alias broken-sticky)' > .#dune-output 2>&1 &
  $ DUNE_PID=$!
  $ wait_for_rpc_server
  $ wait_for_watch_build_summary 1

  $ (cd sub && unset INSIDE_DUNE; dune fmt) 2>&1
  $ cat sub/good.ml
  (* formatted *)
  $ stop_dune_quiet
