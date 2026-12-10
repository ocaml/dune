Only a single context may be marked for merlin. Dune rejects the workspace
before it asks opam about the switch; a fake opam records any call.

  $ export OPAM_LOG=$PWD/opam.log
  $ mkdir bin
  $ cat >bin/opam <<'EOF'
  > #!/bin/sh
  > call=$(printf ' [%s]' "$@")
  > echo "opam$call" >> "$OPAM_LOG"
  > echo "fake opam: unexpected call:$call" >&2
  > exit 2
  > EOF
  $ chmod +x bin/opam
  $ export PATH="$PWD/bin:$PATH"

  $ dune build
  File "dune-workspace", lines 8-12, characters 1-82:
   8 |  (opam
   9 |   (switch foo-switch)
  10 |   (name foo-name)
  11 |   (profile foo-profile)
  12 |   (merlin)))
  Error: you can only have one context for merlin
  [1]

Opam was never called:

  $ test ! -e opam.log
