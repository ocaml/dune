Start Dune in watch mode, sending errors to `/dev/null` to suppress the alerts
about using the unstable module Dune_rpc.

  $ unset XDG_RUNTIME_DIR
  $ export XDG_DATA_HOME="$PWD/.local/share"
  $ mkdir -p $XDG_DATA_HOME

  $ dune build -w 2> /dev/null &

Wait for the program produced by the above step to exist.
  $ i=200; while ! test -f _build/default/hello.exe; do [ "$i" = 0 ] && exit 1; i=$((i - 1)); sleep 0.05; done

Run the program. The program takes care of shutting down the build server.
  $ ../../rpc_client.exe
  Sending ping to server...
  Got response from server...
  Creating progress stream...
  Waiting for next progress event...
  Got progress_event: Success
  Shutting down RPC server...

  $ wait
