Dune follows the NO_COLOR and FORCE_COLOR conventions to decide whether to
color its output. When NO_COLOR is set and non-empty, colors are disabled.
When FORCE_COLOR is set and non-empty, colors are enabled regardless of its
value and of NO_COLOR. Empty values are ignored.

Escape codes are stripped by cram, so we replace them with `?` to observe them.

  $ make_dune_project 3.0

  $ cat > dune << EOF
  > (rule
  > EOF

  $ unset NO_COLOR

Without any variable set, the output isn't a tty, so there are no colors:

  $ dune build 2>&1 | tr '\033' '?'
  File "dune", line 2, characters 0-0:
  Error: unclosed parenthesis at end of input
  [1]

FORCE_COLOR forces colors:

  $ FORCE_COLOR=1 dune build 2>&1 | tr '\033' '?'
  ?[0;1mFile "dune", line 2, characters 0-0:?[0m
  ?[1;31mError?[0m: unclosed parenthesis at end of input
  [1]

Any non-empty value forces colors, including 0:

  $ FORCE_COLOR=0 dune build 2>&1 | tr '\033' '?'
  ?[0;1mFile "dune", line 2, characters 0-0:?[0m
  ?[1;31mError?[0m: unclosed parenthesis at end of input
  [1]

An empty FORCE_COLOR is ignored:

  $ FORCE_COLOR= dune build 2>&1 | tr '\033' '?'
  File "dune", line 2, characters 0-0:
  Error: unclosed parenthesis at end of input
  [1]

FORCE_COLOR takes precedence over NO_COLOR:

  $ NO_COLOR=1 FORCE_COLOR=1 dune build 2>&1 | tr '\033' '?'
  ?[0;1mFile "dune", line 2, characters 0-0:?[0m
  ?[1;31mError?[0m: unclosed parenthesis at end of input
  [1]

CLICOLOR_FORCE is a deprecated alias of FORCE_COLOR, but 0 doesn't force colors:

  $ CLICOLOR_FORCE=1 dune build 2>&1 | tr '\033' '?'
  ?[0;1mFile "dune", line 2, characters 0-0:?[0m
  ?[1;31mError?[0m: unclosed parenthesis at end of input
  [1]

  $ CLICOLOR_FORCE=0 dune build 2>&1 | tr '\033' '?'
  File "dune", line 2, characters 0-0:
  Error: unclosed parenthesis at end of input
  [1]

FORCE_COLOR takes precedence over CLICOLOR_FORCE:

  $ FORCE_COLOR=1 CLICOLOR_FORCE=0 dune build 2>&1 | tr '\033' '?'
  ?[0;1mFile "dune", line 2, characters 0-0:?[0m
  ?[1;31mError?[0m: unclosed parenthesis at end of input
  [1]
