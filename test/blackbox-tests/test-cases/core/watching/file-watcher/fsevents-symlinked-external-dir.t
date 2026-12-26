Repro: an external watched directory accessed through a symlink (such as a
symlinked PATH entry on macOS) is not invalidated when updated because FSEvents
delivers the canonical realpath instead of the symlink path cached in Fs_memo.

  $ setup_xdg_runtime_dir

  $ REAL_EXT=$(cd "$(mktemp -d)" && pwd -P)
  $ LINK_PARENT=$(cd "$(mktemp -d)" && pwd -P)
  $ LINK_EXT="$LINK_PARENT/bin-link"
  $ ln -s "$REAL_EXT" "$LINK_EXT"

  $ printf '#!/bin/sh\necho v1\n' > "$REAL_EXT/my-tool"
  $ chmod +x "$REAL_EXT/my-tool"
  $ export PATH="$LINK_EXT:$PATH"

  $ cat > dune-project <<EOF
  > (lang dune 3.23)
  > EOF

  $ cat > dune <<EOF
  > (rule
  >  (target out)
  >  (action (with-stdout-to out (run my-tool))))
  > EOF

  $ start_dune
  $ build out
  Success
  $ cat _build/default/out
  v1

Update the tool and flush the watcher.
BUG: FSEvents reports [$REAL_EXT/my-tool] while Fs_memo cached
[$LINK_EXT/my-tool], so the rule is not rebuilt:

  $ printf '#!/bin/sh\necho v2\n' > "$REAL_EXT/my-tool"
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build out
  Success
  $ cat _build/default/out
  v1

  $ stop_dune_quiet
  $ rm -rf "$REAL_EXT" "$LINK_PARENT"
