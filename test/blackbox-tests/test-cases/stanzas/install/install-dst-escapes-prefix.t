Destinations in install stanzas that climb above the installation prefix.

  $ cat >dune-project <<EOF
  > (lang dune 3.11)
  > (package
  >  (name foo))
  > (using directory-targets 0.1)
  > (warnings (escaping_paths_in_install_stanza disabled))
  > EOF

  $ touch x

Climbing out of the section directory while staying inside the installation
prefix is allowed:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../x)))
  > EOF
  $ dune build foo.install && grep x _build/default/foo.install
    "_build/install/default/x" {"../../x"}

One more level escapes the installation prefix:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../../x)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[as_in_source_tree_exn] called on something not in source tree",
     { t =
         External
           "$TESTCASE_ROOT/share/foo/../../../x"
     })
  [1]

Same with a (dirs ...) entry:

  $ cat >dune <<EOF
  > (rule
  >  (target (dir d))
  >  (action (progn (run mkdir d) (run touch d/y))))
  > (install
  >  (section share)
  >  (dirs (d as ../../../d)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[as_in_source_tree_exn] called on something not in source tree",
     { t =
         External
           "$TESTCASE_ROOT/share/foo/../../../d"
     })
  [1]

Same with a glob prefix:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (glob_files (x with_prefix ../../..))))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[as_in_source_tree_exn] called on something not in source tree",
     { t =
         External
           "$TESTCASE_ROOT/share/foo/../../../x"
     })
  [1]

A source tree can install its contents directly at the prefix root:

  $ mkdir data
  $ touch data/note.txt
  $ cat >dune <<EOF
  > (install
  >  (section lib)
  >  (source_trees (data as ./../..)))
  > EOF
  $ dune build foo.install && grep note.txt _build/default/foo.install
    "_build/install/default/note.txt" {"./../../note.txt"}

A source tree escaping the installation prefix:

  $ cat >dune <<EOF
  > (install
  >  (section lib)
  >  (source_trees (data as ./../../..)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[as_in_source_tree_exn] called on something not in source tree",
     { t =
         External
           "$TESTCASE_ROOT/lib/foo/../../.."
     })
  [1]
