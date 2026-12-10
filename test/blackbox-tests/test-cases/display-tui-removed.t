Verify that `--display tui` and `(display tui)` produce a clear error directing
users to `dune monitor`.

  $ make_dune_project 3.25

CLI flag `--display tui` fails with a direct error:

  $ dune build --display tui
  Error: The `tui` display mode has been removed. Use `dune monitor` instead.
  [1]

Tab completion for `--display` offers only the supported display modes (and not
`tui`):

  $ dune_complete build --display ""
  progress
  verbose
  short
  quiet

Workspace configuration `(display tui)` fails with a location and the same
message:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (display tui)
  > EOF
  $ dune build
  File "dune-workspace", line 2, characters 9-12:
  2 | (display tui)
               ^^^
  Error: The `tui` display mode has been removed. Use `dune monitor` instead.
  [1]

Typo suggestions for `(display ...)` do not suggest the removed `tui` mode:

  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (display tu)
  > EOF
  $ dune build
  File "dune-workspace", line 2, characters 9-11:
  2 | (display tu)
               ^^
  Error: Unknown value tu
  [1]
  $ rm dune-workspace

User configuration `(display tui)` in `$XDG_CONFIG_HOME/dune/config` fails with
a clean user error (not an uncaught startup exception) and can be bypassed with
`--no-config`:

  $ mkdir -p xdg/dune
  $ cat > xdg/dune/config <<EOF
  > (lang dune 3.25)
  > (display tui)
  > EOF
  $ (
  >   unset INSIDE_DUNE
  >   setup_xdg_runtime_dir
  >   XDG_CONFIG_HOME="$PWD/xdg" dune build --root .
  > )
  File "$TESTCASE_ROOT/xdg/dune/config", line 2, characters 9-12:
  2 | (display tui)
               ^^^
  Error: The `tui` display mode has been removed. Use `dune monitor` instead.
  [1]

  $ (
  >   unset INSIDE_DUNE
  >   setup_xdg_runtime_dir
  >   XDG_CONFIG_HOME="$PWD/xdg" dune build --root . --no-config
  > )
