Verify that flushing the file watcher on macOS flushes events buffered in
non-sync FSEvents streams (both the source stream and external watches).

Use a large FSEvents latency so that after an initial event starts a stream's
coalescing window (due to kFSEventStreamCreateFlagNoDefer), subsequent events
on that stream stay buffered well past the sync RPC unless explicitly flushed.

  $ export DUNE_TRACE=cache,file_watcher,rpc
  $ export DUNE_CONFIG__FSEVENTS_DEBOUNCE=5
  $ export DUNE_CONFIG__FILE_EVENT_DEBOUNCE=0
  $ setup_xdg_runtime_dir

  $ EXT=$(cd "$(mktemp -d)" && pwd -P)
  $ printf '#!/bin/sh\necho 0\n' > "$EXT/ext-primer"
  $ printf '#!/bin/sh\necho original-ext\n' > "$EXT/ext-tool"
  $ chmod +x "$EXT/ext-primer" "$EXT/ext-tool"
  $ export PATH="$EXT:$PATH"

  $ echo original-src > src

  $ cat > dune-project <<EOF
  > (lang dune 3.23)
  > EOF

  $ cat > dune <<EOF
  > (rule
  >  (target out-src)
  >  (deps src)
  >  (action (copy src out-src)))
  > (rule
  >  (target out-ext-primer)
  >  (action (with-stdout-to out-ext-primer (run ext-primer))))
  > (rule
  >  (target out-ext)
  >  (action (with-stdout-to out-ext (run ext-tool))))
  > EOF

Starting Dune writes .#dune-output and _build in the workspace root, which
primes the source FSEvents stream into its 5-second latency window.

  $ start_dune
  $ build out-src out-ext-primer out-ext
  Success
  $ wait_for_watch_build_summary 1
  $ cat _build/default/out-src _build/default/out-ext
  original-src
  original-ext

Edit [src] while the source stream is inside its 5-second latency window and
flush the file watcher. Flushing must deliver the buffered event before
returning so the rebuild observes the update:

  $ echo updated-src > src
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build out-src
  Success
  $ cat _build/default/out-src
  updated-src

Prime the external watched directory stream so it enters its 5-second latency
window, then update [ext-tool] and flush the file watcher. Flushing must also
deliver the buffered external event before returning:

  $ printf '#!/bin/sh\necho 1\n' > "$EXT/ext-primer"
  $ wait_for_trace_jq_true '
  >   any(.[]; .name == "fs_update"
  >            and (.args.path | endswith("/ext-primer"))
  >            and .args.result == "changed")' 1000
  $ printf '#!/bin/sh\necho updated-ext\n' > "$EXT/ext-tool"
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build out-ext
  Success
  $ cat _build/default/out-ext
  updated-ext

  $ stop_dune_quiet
  $ rm -rf "$EXT"
