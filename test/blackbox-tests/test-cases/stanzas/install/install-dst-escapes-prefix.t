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

Destinations resolving directly to the installation prefix root:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../..)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Scheme attempted to generate rules in a directory it promised not to touch",
     { directories = [ In_build_dir "install" ] })
  [1]

  $ cat >dune <<EOF
  > (rule
  >  (target (dir d))
  >  (action (progn (run mkdir d) (run touch d/y))))
  > (install
  >  (section share)
  >  (dirs (d as ../..)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Scheme attempted to generate rules in a directory it promised not to touch",
     { directories = [ In_build_dir "install" ] })
  [1]

A depth-1 section hits the prefix root with one level and escapes with two:

  $ cat >dune <<EOF
  > (install
  >  (section share_root)
  >  (files (x as ..)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("Scheme attempted to generate rules in a directory it promised not to touch",
     { directories = [ In_build_dir "install" ] })
  [1]

  $ cat >dune <<EOF
  > (install
  >  (section share_root)
  >  (files (x as ../../x)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[as_in_source_tree_exn] called on something not in source tree",
     { t =
         External
           "$TESTCASE_ROOT/share/../../x"
     })
  [1]

Climbing into a directory named _build inside the prefix:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../_build/x)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[as_in_source_tree_exn] called on something not in source tree",
     { t = In_build_dir "x" })
  [1]

The same destination in the package layout used by (deps (package ...)) and
in the sysroot of a findlib toolchain:

  $ cat >>dune <<EOF
  > (rule
  >  (deps (package foo))
  >  (action (with-stdout-to out (echo ok))))
  > EOF
  $ dune build out 2>&1 | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[as_in_source_tree_exn] called on something not in source tree",
     { t = In_build_dir "x" })
  [1]
  $ find _build/_private/default/.packages -path '*/_build/x' \
  >   | sed 's/[0-9a-f]\{32\}/$DIGEST/'
  find: '_build/_private/default/.packages': No such file or directory
  [1]
  $ mkdir -p etc/findlib.conf.d
  $ touch etc/findlib.conf etc/findlib.conf.d/foo.conf
  $ OCAMLFIND_CONF=$PWD/etc/findlib.conf dune build @install -x foo 2>&1 \
  >   | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[as_in_source_tree_exn] called on something not in source tree",
     { t = In_build_dir "x" })
  [1]
  $ grep _build/x _build/default.foo/foo-foo.install
  grep: _build/default.foo/foo-foo.install: No such file or directory
  [2]

Backslashes are not directory separators on Unix, so this destination is a
single file name inside the section directory:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ..\\..\\..\\x)))
  > EOF
  $ dune build foo.install && grep '\\' _build/default/foo.install
    "_build/install/default/share/foo/..\\..\\..\\x"

With several destinations escaping the prefix, the first one is reported,
also when describing the entries of the package:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../../x) (x as ../../../y)))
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
  $ dune describe package-entries 2>&1 | sed '/^Raised at/,$d' \
  >   | grep -E '\(dst|Error'
        (dst META)
        (dst dune-package)
        (dst ../../../x)
        (dst ../../../y)

Binaries are the direct children of the bin directory. A bin destination
escaping the prefix does not break unrelated targets:

  $ cat >dune <<EOF
  > (install
  >  (section bin)
  >  (files (x as ./../../x)))
  > (rule (with-stdout-to y (echo y)))
  > EOF
  $ dune build y 2>&1 | sed '/^Raised at/,$d'
  Error: path outside the workspace: ./../../x from .
  [1]
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Error: path outside the workspace: ./../../x from .
  [1]

A bin destination leaving and re-entering bin is a binary:

  $ cat >dune <<EOF
  > (install
  >  (section bin)
  >  (files (x as ./../bin/x)))
  > (rule (with-stdout-to y (echo %{bin:x})))
  > EOF
  $ dune build y 2>&1 | sed '/^Raised at/,$d' && cat _build/default/y
  Error: path outside the workspace: ./../bin/x from .
  [1]

Site destinations are resolved against the site directory. They may leave it
while staying inside the prefix:

  $ cat >dune-project <<EOF
  > (lang dune 3.11)
  > (using dune_site 0.1)
  > (package
  >  (name foo)
  >  (sites (share data) (share_root root_data)))
  > (warnings (escaping_paths_in_install_stanza disabled))
  > EOF
  $ cat >dune <<EOF
  > (install
  >  (section (site (foo data)))
  >  (files (x as ../../../x)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d' \
  >   && grep '"x"\|/x"' _build/default/foo.install
  Error: path outside the workspace: ../../../x from data
  -> required by Computing installable artifacts for package foo
  -> required by _build/default/foo.install
  [1]

  $ cat >dune <<EOF
  > (install
  >  (section (site (foo root_data)))
  >  (files (x as ./../../../x)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Error: path outside the workspace: ./../../../x from root_data
  -> required by Computing installable artifacts for package foo
  -> required by _build/default/foo.install
  [1]

Internal .. segments and repeated slashes with default warnings:

  $ cat >dune-project <<EOF
  > (lang dune 3.11)
  > (package
  >  (name foo))
  > EOF

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as a/../../../../x)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[as_in_source_tree_exn] called on something not in source tree",
     { t =
         External
           "$TESTCASE_ROOT/share/foo/a/../../../../x"
     })
  [1]

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as a//../../../../x)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("[as_in_source_tree_exn] called on something not in source tree",
     { t =
         External
           "$TESTCASE_ROOT/share/foo/a//../../../../x"
     })
  [1]

The warning for destinations beginning with .. is only given for accepted
destinations, once:

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../../x)))
  > EOF
  $ dune build 2>&1 | sed '/^Raised at/,$d'
  File "dune", line 3, characters 14-24:
  3 |  (files (x as ../../../x)))
                    ^^^^^^^^^^
  Warning: The destination path ../../../x begins with .. which will become an
  error in a future version of Dune. Destinations of files in install stanzas
  beginning with .. will be disallowed to prevent a package's installed files
  from escaping that package's install directories.
  Hint: To disable this warning, add the following to your dune-project file:
  (warnings (escaping_paths_in_install_stanza disabled))
  File "dune", line 3, characters 14-24:
  3 |  (files (x as ../../../x)))
                    ^^^^^^^^^^
  Warning: The destination path ../../../x begins with .. which will become an
  error in a future version of Dune. Destinations of files in install stanzas
  beginning with .. will be disallowed to prevent a package's installed files
  from escaping that package's install directories.
  Hint: To disable this warning, add the following to your dune-project file:
  (warnings (escaping_paths_in_install_stanza disabled))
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

  $ cat >dune <<EOF
  > (install
  >  (section share)
  >  (files (x as ../../x)))
  > EOF
  $ dune build 2>&1 | grep -c Warning
  2

The files of a documentation stanza also check for destinations beginning
with ..:

  $ touch a.mld
  $ cat >dune <<EOF
  > (documentation
  >  (mld_files)
  >  (files (a.mld as ../a.mld)))
  > EOF
  $ dune build foo.install 2>&1 | sed '/^Raised at/,$d'
  File "dune", line 3, characters 18-26:
  3 |  (files (a.mld as ../a.mld)))
                        ^^^^^^^^
  Warning: The destination path ../a.mld begins with .. which will become an
  error in a future version of Dune. Destinations of files in install stanzas
  beginning with .. will be disallowed to prevent a package's installed files
  from escaping that package's install directories.
  Hint: To disable this warning, add the following to your dune-project file:
  (warnings (escaping_paths_in_install_stanza disabled))
  File "dune", line 3, characters 9-14:
  3 |  (files (a.mld as ../a.mld)))
               ^^^^^
  Error: path outside the workspace: ../a.mld from .
  [1]
