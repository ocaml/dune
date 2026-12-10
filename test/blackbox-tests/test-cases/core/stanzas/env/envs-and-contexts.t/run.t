Regression test for https://github.com/ocaml/dune/issues/1016#issuecomment-411390740

Both contexts are opam contexts. A fake opam answers dune's queries about the
switch and records how it was called, one bracketed argument at a time. It
fails loudly on any call it does not expect.

  $ export OPAM_LOG=$PWD/opam.log
  $ export FAKE_OPAM_SWITCH_PREFIX=$PWD/switch
  $ mkdir bin
  $ cat >bin/opam <<'EOF'
  > #!/bin/sh
  > call=$(printf ' [%s]' "$@")
  > echo "opam$call" >> "$OPAM_LOG"
  > fail() {
  >   echo "fake opam: unexpected call:$call" >&2
  >   exit 2
  > }
  > esc() { printf '%s' "$1" | sed 's/[\\"]/\\&/g'; }
  > case "$1" in
  >   --version)
  >     [ $# -eq 2 ] && [ "$2" = --color=never ] || fail
  >     echo 2.1.0 ;;
  >   config)
  >     [ $# -eq 6 ] && [ "$2" = env ] && [ "$3" = --switch ] \
  >       && [ "$5" = --sexp ] && [ "$6" = --set-switch ] || fail
  >     printf '(("OPAM_SWITCH_PREFIX" "%s"))\n' \
  >       "$(esc "$FAKE_OPAM_SWITCH_PREFIX")" ;;
  >   *) fail ;;
  > esac
  > EOF
  $ chmod +x bin/opam
  $ export PATH="$PWD/bin:$PATH"

Each context picks the flags of its own profile from the workspace env stanza:

  $ dune printenv --field flags
  Environment for context dev:
    (flags (dev-flags))
  
  Environment for context release:
    (flags (release-flags))
  

Both contexts use the same switch, so dune checks the opam version and asks for
the switch environment once:

  $ sort opam.log
  opam [--version] [--color=never]
  opam [config] [env] [--switch] [default] [--sexp] [--set-switch]
