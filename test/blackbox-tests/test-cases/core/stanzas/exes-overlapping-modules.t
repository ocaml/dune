Two executables in the same directory without a modules field claim every
module, but this is not reported. See #11518.

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > EOF

  $ cat >dune <<EOF
  > (executable (name main1))
  > (executable (name main2))
  > EOF

  $ touch main1.ml main2.ml

Building one of the executables succeeds:

  $ dune build ./main1.exe

But @check fails with a confusing error:

  $ dune build @check 2>&1 | grep Error | sort
  Error: Could not find the .cmi file for interface main1.mli.
  Error: Could not find the .cmi file for interface main2.mli.
  [1]

The same happens with a test and an executable:

  $ cat >dune <<EOF
  > (test (name main1))
  > (executable (name main2))
  > EOF

  $ dune build @check 2>&1 | grep Error | sort
  Error: Could not find the .cmi file for interface main1.mli.
  Error: Could not find the .cmi file for interface main2.mli.
  [1]
