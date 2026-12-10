A workspace context can be defined using an opam switch. Dune asks opam for its
version and for the environment of the switch, then builds in that environment.
A fake opam answers those queries and records how it was called, one bracketed
argument at a time. It fails loudly on any call it does not expect.

  $ export OPAM_LOG=$PWD/opam.log
  $ export FAKE_OPAM_SWITCH_PREFIX=$PWD/switch
  $ mkdir -p bin switch/bin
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
  >     [ $# -ge 2 ] && [ "$2" = env ] || fail
  >     shift 2
  >     if [ "$1" = --root ]; then
  >       [ $# -ge 2 ] || fail
  >       shift 2
  >     fi
  >     [ $# -eq 4 ] && [ "$1" = --switch ] && [ "$3" = --sexp ] \
  >       && [ "$4" = --set-switch ] || fail
  >     case "$2" in
  >       no-prefix-switch) echo '()' ;;
  >       *)
  >         prefix=$(esc "$FAKE_OPAM_SWITCH_PREFIX")
  >         path=$(esc "$FAKE_OPAM_SWITCH_PREFIX/bin:$PATH")
  >         var=$(esc "set by opam for $2")
  >         printf '(("OPAM_SWITCH_PREFIX" "%s")\n' "$prefix"
  >         printf ' ("PATH" "%s")\n' "$path"
  >         printf ' ("FAKE_OPAM_VAR" "%s"))\n' "$var" ;;
  >     esac ;;
  >   *) fail ;;
  > esac
  > EOF
  $ cat >switch/bin/switch-tool <<'EOF'
  > #!/bin/sh
  > echo "switch-tool found in the switch's PATH"
  > EOF
  $ chmod +x bin/opam switch/bin/switch-tool
  $ export PATH="$PWD/bin:$PATH"

  $ dune build _build/foo-name/info _build/bar-name/info

Dune checks the opam version once and asks for the environment of each switch,
passing the root when the workspace sets one:

  $ sort opam.log
  opam [--version] [--color=never]
  opam [config] [env] [--root] [/path/to/opam-root] [--switch] [bar-switch] [--sexp] [--set-switch]
  opam [config] [env] [--switch] [foo-switch] [--sexp] [--set-switch]

Each context uses its own profile, sees the variables opam exported and finds
binaries through the PATH opam returned:

  $ cat _build/foo-name/info
  profile: foo-profile
  FAKE_OPAM_VAR=set by opam for foo-switch
  switch-tool found in the switch's PATH
  $ cat _build/bar-name/info
  profile: dev
  FAKE_OPAM_VAR=set by opam for bar-switch
  switch-tool found in the switch's PATH

Dune refuses to create an opam context when opam does not set
OPAM_SWITCH_PREFIX for the switch:

  $ cat >no-prefix-workspace <<EOF
  > (lang dune 3.0)
  > (context (opam (switch no-prefix-switch)))
  > EOF
  $ rm opam.log
  $ dune build --workspace no-prefix-workspace
  File "$TESTCASE_ROOT/no-prefix-workspace", line 2, characters 9-41:
  2 | (context (opam (switch no-prefix-switch)))
               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: opam doesn't set the environment variable OPAM_SWITCH_PREFIX. I cannot
  create an opam build context without opam setting this variable.
  [1]
  $ sort opam.log
  opam [--version] [--color=never]
  opam [config] [env] [--switch] [no-prefix-switch] [--sexp] [--set-switch]
