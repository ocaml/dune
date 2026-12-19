End-to-end test running Dune builds remotely through `dune-reapi` against a
real local NativeLink REAPI v2 server (plaintext, TLS, ByteStream, ActionCache,
symlinks, selective invalidation, and mid-build server crash recovery).

  $ make_dune_project 3.26

Generate a temporary self-signed TLS certificate for `localhost`, then allocate
three free localhost ports and start NativeLink (CAS + ActionCache + Scheduler
+ local worker).

  $ NL_DIR="$PWD/nl-data"
  $ mkdir -p "$NL_DIR"
  $ if ! openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 -nodes \
  >   -keyout "$NL_DIR/server.key" -out "$NL_DIR/server.crt" \
  >   -days 1 -subj "/CN=127.0.0.1" \
  >   -addext "basicConstraints=critical,CA:TRUE" \
  >   -addext "subjectAltName=IP:127.0.0.1,DNS:localhost" >"$NL_DIR/openssl.log" 2>&1; then
  >   cat "$NL_DIR/openssl.log"
  >   exit 1
  > fi

  $ read -r PUBLIC_PORT TLS_PORT WORKER_PORT < <(python3 -c '
  > import socket
  > s1 = socket.socket(); s1.bind(("127.0.0.1", 0))
  > s2 = socket.socket(); s2.bind(("127.0.0.1", 0))
  > s3 = socket.socket(); s3.bind(("127.0.0.1", 0))
  > print(s1.getsockname()[1], s2.getsockname()[1], s3.getsockname()[1])
  > s1.close(); s2.close(); s3.close()
  > ')

  $ cat > nl.json <<EOF
  > {
  >   "stores": [
  >     {
  >       "name": "CAS_MAIN_STORE",
  >       "memory": { "eviction_policy": { "max_bytes": 500000000 } }
  >     },
  >     {
  >       "name": "AC_MAIN_STORE",
  >       "memory": { "eviction_policy": { "max_bytes": 500000000 } }
  >     },
  >     {
  >       "name": "WORKER_FAST_SLOW_STORE",
  >       "fast_slow": {
  >         "fast": {
  >           "filesystem": {
  >             "content_path": "$NL_DIR/worker-content",
  >             "temp_path": "$NL_DIR/worker-tmp",
  >             "eviction_policy": { "max_bytes": 500000000 }
  >           }
  >         },
  >         "slow": {
  >           "ref_store": { "name": "CAS_MAIN_STORE" }
  >         }
  >       }
  >     }
  >   ],
  >   "schedulers": [
  >     {
  >       "name": "MAIN_SCHEDULER",
  >       "simple": {
  >         "supported_platform_properties": {
  >           "cpu_count": "minimum",
  >           "OSFamily": "priority"
  >         }
  >       }
  >     }
  >   ],
  >   "workers": [
  >     {
  >       "local": {
  >         "worker_api_endpoint": { "uri": "grpc://127.0.0.1:$WORKER_PORT" },
  >         "cas_fast_slow_store": "WORKER_FAST_SLOW_STORE",
  >         "upload_action_result": { "ac_store": "AC_MAIN_STORE" },
  >         "work_directory": "$NL_DIR/work",
  >         "platform_properties": {
  >           "cpu_count": { "values": ["1"] },
  >           "OSFamily": { "values": [""] }
  >         }
  >       }
  >     }
  >   ],
  >   "servers": [
  >     {
  >       "name": "local",
  >       "listener": { "http": { "socket_address": "127.0.0.1:$PUBLIC_PORT" } },
  >       "services": {
  >         "cas": [{ "cas_store": "CAS_MAIN_STORE" }],
  >         "ac": [{ "ac_store": "AC_MAIN_STORE" }],
  >         "bytestream": [{ "cas_store": "CAS_MAIN_STORE" }],
  >         "execution": [{ "cas_store": "CAS_MAIN_STORE", "scheduler": "MAIN_SCHEDULER" }],
  >         "capabilities": [{ "remote_execution": { "scheduler": "MAIN_SCHEDULER" } }]
  >       }
  >     },
  >     {
  >       "name": "local_tls",
  >       "listener": {
  >         "http": {
  >           "socket_address": "127.0.0.1:$TLS_PORT",
  >           "tls": {
  >             "cert_file": "$NL_DIR/server.crt",
  >             "key_file": "$NL_DIR/server.key"
  >           }
  >         }
  >       },
  >       "services": {
  >         "cas": [{ "cas_store": "CAS_MAIN_STORE" }],
  >         "ac": [{ "ac_store": "AC_MAIN_STORE" }],
  >         "bytestream": [{ "cas_store": "CAS_MAIN_STORE" }],
  >         "execution": [{ "cas_store": "CAS_MAIN_STORE", "scheduler": "MAIN_SCHEDULER" }],
  >         "capabilities": [{ "remote_execution": { "scheduler": "MAIN_SCHEDULER" } }]
  >       }
  >     },
  >     {
  >       "name": "worker_api",
  >       "listener": { "http": { "socket_address": "127.0.0.1:$WORKER_PORT" } },
  >       "services": {
  >         "worker_api": { "scheduler": "MAIN_SCHEDULER" },
  >         "health": {}
  >       }
  >     }
  >   ]
  > }
  > EOF

  $ nativelink nl.json </dev/null > nl.log 2>&1 &
  $ NL_PID=$!
  $ cleanup() {
  >   if kill -0 "$NL_PID" 2>/dev/null; then
  >     kill "$NL_PID" 2>/dev/null || true
  >     for _ in $(seq 1 20); do
  >       kill -0 "$NL_PID" 2>/dev/null || break
  >       sleep 0.05
  >     done
  >     kill -9 "$NL_PID" 2>/dev/null || true
  >   fi
  >   wait "$NL_PID" 2>/dev/null || true
  > }
  $ trap cleanup EXIT INT TERM

Wait for NativeLink to accept gRPC requests and verify capabilities.

  $ ENDPOINT="grpc://127.0.0.1:$PUBLIC_PORT"
  $ READY=0
  $ for _ in $(seq 1 100); do
  >   if out=$(dune-reapi --endpoint "$ENDPOINT" --check-capabilities 2>/dev/null); then
  >     echo "$out" | sed "s/:$PUBLIC_PORT /:<PORT> /"
  >     READY=1
  >     break
  >   fi
  >   kill -0 "$NL_PID" 2>/dev/null || break
  >   sleep 0.1
  > done
  > if [ "$READY" -ne 1 ]; then
  >   echo "NativeLink failed to start:"
  >   cat nl.log
  >   exit 1
  > fi
  REAPI server reachable: grpc://127.0.0.1:<PORT> (exec_enabled=true, max_batch_total_size_bytes=65536)

Create an OCaml project exercising libraries, executables, stdout redirects,
directory targets, symlink targets, 320 KB ByteStream transfers, and local
copy fallback.

  $ cat > dune <<'EOF'
  > (library
  >  (name greeter)
  >  (modules greeter))
  > 
  > (executable
  >  (name main)
  >  (modules main)
  >  (libraries greeter))
  > 
  > (rule
  >  (target greet.txt)
  >  (deps input.txt)
  >  (action
  >   (with-stdout-to %{target}
  >    (bash "tr '[:lower:]' '[:upper:]' < input.txt"))))
  > 
  > (rule
  >  (targets (dir gen_dir))
  >  (deps input.txt)
  >  (action
  >   (bash "mkdir -p gen_dir && cp input.txt gen_dir/copied.txt")))
  > 
  > (rule
  >  (target local_copy.txt)
  >  (deps greet.txt)
  >  (action (copy greet.txt local_copy.txt)))
  > 
  > (rule
  >  (target big_out.bin)
  >  (deps big_in.bin)
  >  (action
  >   (with-stdout-to %{target}
  >    (bash "tr '[:lower:]' '[:upper:]' < big_in.bin"))))
  > 
  > (rule
  >  (target sym_out.txt)
  >  (deps input.txt)
  >  (action (bash "ln -s input.txt sym_out.txt")))
  > EOF

  $ python3 -c 'print("abcdefghij" * 32000, end="")' > big_in.bin

  $ cat > input.txt <<'EOF'
  > hello remote world
  > EOF

  $ cat > greeter.mli <<'EOF'
  > val message : string -> string
  > EOF

  $ cat > greeter.ml <<'EOF'
  > let message who = "Hello from REAPI, " ^ who ^ "!"
  > EOF

  $ cat > main.ml <<'EOF'
  > let () = print_endline (Greeter.message "Dune")
  > EOF

Cold build: compile OCaml modules, link executable, and run user rules
remotely through NativeLink.

  $ export DUNE_TRACE=action
  $ RUNNER="dune-reapi --endpoint $ENDPOINT"
  $ dune build --remote-action-runner "$RUNNER" ./main.exe ./greet.txt ./gen_dir ./local_copy.txt ./big_out.bin ./sym_out.txt

  $ ./_build/default/main.exe
  Hello from REAPI, Dune!
  $ cat _build/default/greet.txt
  HELLO REMOTE WORLD
  $ cat _build/default/gen_dir/copied.txt
  hello remote world
  $ cat _build/default/local_copy.txt
  HELLO REMOTE WORLD
  $ cat _build/default/sym_out.txt
  hello remote world
  $ python3 -c '
  > data = open("_build/default/big_out.bin").read()
  > assert len(data) == 320000 and data == "ABCDEFGHIJ" * 32000
  > print("big_out ok:", len(data))
  > '
  big_out ok: 320000

Verify that OCaml compilation and user rules ran remotely with cache misses
on the cold build.

  $ dune trace cat | jq -s '
  >   [ .[] | select(.name == "remote-rule") ] as $r
  >   | [ .[] | select(.name == "reapi-merkle") ] as $m
  >   | [ .[] | select(.name == "reapi-cas-upload") ] as $u
  >   | [ .[] | select(.name == "reapi-execute") ] as $e
  >   | [ .[] | select(.name == "reapi-cas-download") ] as $d
  >   | [ .[] | select(.name == "reapi-materialize") ] as $mat
  >   | [ .[] | select(.name == "reapi-capabilities") ] as $caps
  >   | ($r | map(.args.digest)) as $rdigests
  >   | { count_gt_zero: (($r | length) >= 5)
  >     , any_cached: ($r | any(.args.cached == true))
  >     , has_ocaml_compiler: ($r | any(.args.prog | test("ocaml")))
  >     , reapi_caps: (($caps | length) == 1)
  >     , reapi_phases: (($m | length) >= 5 and ($u | length) >= 1 and ($e | length) >= 5 and ($d | length) >= 1 and ($mat | length) >= 5)
  >     , digests_correlate: ($m | all(.args.digest as $dg | $rdigests | index($dg) != null))
  >     }
  > '
  {
    "count_gt_zero": true,
    "any_cached": false,
    "has_ocaml_compiler": true,
    "reapi_caps": true,
    "reapi_phases": true,
    "digests_correlate": true
  }

Warm build after wiping `_build/`: NativeLink's ActionCache serves every
ActionResult (`all_cached: true`).

  $ rm -rf _build
  $ dune build --remote-action-runner "$RUNNER" ./main.exe ./greet.txt ./gen_dir ./local_copy.txt ./big_out.bin ./sym_out.txt

  $ ./_build/default/main.exe
  Hello from REAPI, Dune!
  $ cat _build/default/greet.txt
  HELLO REMOTE WORLD
  $ cat _build/default/gen_dir/copied.txt
  hello remote world
  $ cat _build/default/sym_out.txt
  hello remote world
  $ python3 -c '
  > data = open("_build/default/big_out.bin").read()
  > assert len(data) == 320000 and data == "ABCDEFGHIJ" * 32000
  > print("warm big_out ok:", len(data))
  > '
  warm big_out ok: 320000

  $ dune trace cat | jq -s '
  >   [ .[] | select(.name == "remote-rule") ] as $r
  >   | [ .[] | select(.name == "reapi-ac-lookup") ] as $ac
  >   | [ .[] | select(.name == "reapi-execute") ] as $e
  >   | [ .[] | select(.name == "reapi-cas-upload") ] as $u
  >   | { count_gt_zero: (($r | length) >= 5)
  >     , all_cached: ($r | all(.args.cached == true))
  >     , all_ac_hits: (($ac | length) >= 5 and ($ac | all(.args.hit == true and .args.stale == false)))
  >     , no_exec_or_upload: (($e | length) == 0 and ($u | length) == 0)
  >     }
  > '
  {
    "count_gt_zero": true,
    "all_cached": true,
    "all_ac_hits": true,
    "no_exec_or_upload": true
  }

Modify `input.txt`: `greet.txt` re-executes remotely (cache miss) while
`main.exe` rules remain cached after wiping `_build/`.

  $ echo "hello updated world" > input.txt
  $ rm -rf _build
  $ dune build --remote-action-runner "$RUNNER" ./main.exe ./greet.txt
  $ cat _build/default/greet.txt
  HELLO UPDATED WORLD

  $ dune trace cat | jq -s '
  >   [ .[] | select(.name == "remote-rule") ] as $r
  >   | { any_cached: ($r | any(.args.cached == true))
  >     , any_uncached: ($r | any(.args.cached == false))
  >     }
  > '
  {
    "any_cached": true,
    "any_uncached": true
  }

Verify `--skip-cache-lookup` forces re-execution on a warm cache.

  $ rm -rf _build
  $ dune build --remote-action-runner "$RUNNER --skip-cache-lookup" ./greet.txt
  $ dune trace cat | jq -s '
  >   [ .[] | select(.name == "remote-rule") ] as $r
  >   | { count: ($r | length), any_cached: ($r | any(.args.cached == true)) }
  > '
  {
    "count": 1,
    "any_cached": false
  }

Verify non-zero exit codes from a workspace-relative executable script are
reported cleanly without OS-dependent shell path wrapping.

  $ cat > fail.sh <<'EOF'
  > #!/bin/sh
  > echo boom-stderr >&2
  > exit 7
  > EOF
  $ chmod +x fail.sh

  $ cat >> dune <<'EOF'
  > (rule
  >  (target fail.txt)
  >  (deps ./fail.sh)
  >  (action (run ./fail.sh)))
  > EOF

  $ dune build --remote-action-runner "$RUNNER" ./fail.txt
  File "dune", lines 39-42, characters 0-69:
  39 | (rule
  40 |  (target fail.txt)
  41 |  (deps ./fail.sh)
  42 |  (action (run ./fail.sh)))
  Error: Command exited with code 7.
  Command: default/fail.sh
  boom-stderr
  [1]

Verify OCaml compiler errors render with Dune's native embedded-location
diagnostics (no extra "Command exited with code 2" wrapper).

  $ cat > bad.ml <<'EOF'
  > let x : int = "bad"
  > EOF
  $ cat >> dune <<'EOF'
  > (executable
  >  (name bad)
  >  (modules bad))
  > EOF
  $ dune build --remote-action-runner "$RUNNER" ./bad.exe
  File "bad.ml", line 1, characters 14-19:
  1 | let x : int = "bad"
                    ^^^^^
  Error: This constant has type string but an expression was expected of type
           int
  [1]

Verify TLS (`grpcs://`) end-to-end against NativeLink's TLS listener using
`--ca-cert` (capabilities, cold remote execution, and shared ActionCache hit).

  $ TLS_ENDPOINT="grpcs://127.0.0.1:$TLS_PORT"
  $ dune-reapi --endpoint "$TLS_ENDPOINT" --ca-cert "$NL_DIR/server.crt" --check-capabilities | sed "s/:$TLS_PORT /:<PORT> /"
  REAPI server reachable: grpcs://127.0.0.1:<PORT> (exec_enabled=true, max_batch_total_size_bytes=65536)

  $ cat >> dune <<'EOF'
  > (rule
  >  (target tls_out.txt)
  >  (deps input.txt)
  >  (action
  >   (with-stdout-to %{target}
  >    (bash "echo over-tls && cat input.txt"))))
  > EOF

  $ TLS_RUNNER="dune-reapi --endpoint $TLS_ENDPOINT --ca-cert $NL_DIR/server.crt"
  $ rm -rf _build
  $ dune build --remote-action-runner "$TLS_RUNNER" ./tls_out.txt ./greet.txt
  $ cat _build/default/tls_out.txt
  over-tls
  hello updated world
  $ cat _build/default/greet.txt
  HELLO UPDATED WORLD

Verify that `greet.txt` was served from NativeLink's ActionCache over TLS
while the new `tls_out.txt` rule executed remotely over TLS.

  $ dune trace cat | jq -s '
  >   [ .[] | select(.name == "remote-rule") ] as $r
  >   | { count: ($r | length)
  >     , any_cached: ($r | any(.args.cached == true))
  >     , any_uncached: ($r | any(.args.cached == false))
  >     }
  > '
  {
    "count": 2,
    "any_cached": true,
    "any_uncached": true
  }

Verify mid-build server crash (`SIGKILL`) fails promptly instead of hanging.

  $ cat >> dune <<EOF
  > (rule
  >  (target slow.txt)
  >  (action (bash "touch '$PWD/slow.started' && sleep 10 && echo done > slow.txt")))
  > EOF

  $ (
  >   for _ in $(seq 1 100); do
  >     [ -f "$PWD/slow.started" ] && break
  >     sleep 0.05
  >   done
  >   kill -9 "$NL_PID" 2>/dev/null || true
  > ) &
  $ KILLER_PID=$!
  $ dune build --remote-action-runner "$RUNNER --skip-cache-lookup" ./slow.txt 2>&1 | grep -E "Remote action runner failed|gRPC" | sed 's/gRPC transport error: .*/gRPC transport error: <REASON>/' | sed -n '1,2p'
  Error: Remote action runner failed to execute action.
  gRPC transport error: <REASON>
  [1]
  $ wait "$KILLER_PID" 2>/dev/null || true

Combining `--remote-action-runner` with `--action-runner` is rejected.

  $ dune build --action-runner --remote-action-runner "$RUNNER" ./greet.txt
  Error: --remote-action-runner cannot be combined with --action-runner or
  --sandbox-actions.
  [1]
