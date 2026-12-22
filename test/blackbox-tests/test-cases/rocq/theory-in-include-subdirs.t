A rocq.theory stanza in a sub-directory of a directory with
(include_subdirs qualified). See #16612.

  $ make_rocq_project 3.23 0.13

  $ cat >dune <<EOF
  > (include_subdirs qualified)
  > EOF

  $ mkdir demo
  $ cat >demo/dune <<EOF
  > (rocq.theory
  >  (name Demo)
  >  (modules Example))
  > EOF
  $ echo 'Definition a := 1.' > demo/Example.v

  $ dune build 2>&1 | sed '/^Raised at/,$d'
  File "demo/dune", lines 1-3, characters 0-45:
  1 | (rocq.theory
  2 |  (name Demo)
  3 |  (modules Example))
  Error: This stanza is not allowed in a sub-directory of directory with
  (include_subdirs qualified).
  Hint: add (include_subdirs no) to this file.
  [1]

The same when the parent directory has a theory of its own:

  $ rm -r dune demo
  $ mkdir -p L/S01
  $ cat >L/dune <<EOF
  > (include_subdirs qualified)
  > (rocq.theory
  >  (name L)
  >  (theories L.S01))
  > EOF
  $ cat >L/S01/dune <<EOF
  > (rocq.theory
  >  (name L.S01))
  > EOF
  $ echo 'From L.S01 Require Import F__a.' > L/F.v
  $ echo 'Definition a := 1.' > L/S01/F__a.v

  $ dune build 2>&1 | sed '/^Raised at/,$d'
  File "L/S01/dune", lines 1-2, characters 0-27:
  1 | (rocq.theory
  2 |  (name L.S01))
  Error: This stanza is not allowed in a sub-directory of directory with
  (include_subdirs qualified).
  Hint: add (include_subdirs no) to this file.
  [1]
