Building a generated include file should not require loading its consumers.

  $ make_dune_project 3.23
  $ echo '(rule (write-file rules.inc ""))' > dune
  $ mkdir use
  $ echo '(dynamic_include ../rules.inc)' > use/dune
  $ dune build rules.inc

An unused alias makes compilation database discovery visit use/ while loading
root rules. Loading use/ then needs rules.inc from those same root rules.

  $ echo '(alias (name unused))' >> use/dune
  $ dune build rules.inc
  Error: Dependency cycle between:
     Computing directory contents of _build/default/use
  -> dynamic_include rules.inc in directory use
  -> Computing directory contents of _build/default/use
  [1]

With compilation database discovery disabled, the same build succeeds.

  $ make_dune_project 3.22
  $ dune build rules.inc
