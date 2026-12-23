Two executables in the same directory without a modules field claim every
module. Since 3.27 this is reported like it is for libraries. See #11518.

  $ cat >dune-project <<EOF
  > (lang dune 3.27)
  > EOF

  $ cat >dune <<EOF
  > (executable (name main1))
  > (executable (name main2))
  > EOF

  $ touch main1.ml main2.ml

  $ dune build ./main1.exe
  File "dune", line 1, characters 0-0:
  Error: Module "Main1" is used in several stanzas:
  - dune:1
  - dune:2
  To fix this error, you must specify explicit "modules" fields so that each
  module belongs to only one stanza. Stanzas without an explicit "modules"
  field use all modules in the directory by default. This applies to library,
  executable, executables, test, tests, and melange.emit stanzas.
  File "dune", line 1, characters 0-0:
  Error: Module "Main2" is used in several stanzas:
  - dune:1
  - dune:2
  To fix this error, you must specify explicit "modules" fields so that each
  module belongs to only one stanza. Stanzas without an explicit "modules"
  field use all modules in the directory by default. This applies to library,
  executable, executables, test, tests, and melange.emit stanzas.
  [1]

  $ dune build @check 2>&1 | grep Error | sort
  Error: Module "Main1" is used in several stanzas:
  Error: Module "Main2" is used in several stanzas:
  [1]

The same happens with a test and an executable:

  $ cat >dune <<EOF
  > (test (name main1))
  > (executable (name main2))
  > EOF

  $ dune build @check 2>&1 | grep Error | sort
  Error: Module "Main1" is used in several stanzas:
  Error: Module "Main2" is used in several stanzas:
  [1]

Explicit modules fields fix it:

  $ cat >dune <<EOF
  > (executable (name main1) (modules main1))
  > (executable (name main2) (modules main2))
  > EOF

  $ dune build @check

An executable and a melange.emit stanza may share modules, since they are built
separately:

  $ cat >dune-project <<EOF
  > (lang dune 3.27)
  > (using melange 1.0)
  > EOF

  $ cat >dune <<EOF
  > (executable (name main1) (modules main1))
  > (melange.emit (target out) (modules main1))
  > EOF

  $ dune build ./main1.exe

Before 3.27, the overlap is not reported and @check fails with a confusing
error:

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > EOF

  $ cat >dune <<EOF
  > (executable (name main1))
  > (executable (name main2))
  > EOF

  $ dune build ./main1.exe

  $ dune build @check 2>&1 | grep Error | sort
  Error: Could not find the .cmi file for interface main1.mli.
  Error: Could not find the .cmi file for interface main2.mli.
  [1]
