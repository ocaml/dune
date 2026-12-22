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
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Map.find_exn: failed to find key", { key = [ "Demo" ]; keys = [] })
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
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Map.find_exn: failed to find key",
     { key = [ "L"; "S01" ]; keys = [ [ "L" ] ] })
  [1]
