Extracted files must be in the directory of the rocq.extraction stanza.
Naming a file in a subdirectory:

  $ make_rocq_project 3.23 0.13

  $ cat >extr.v <<EOF
  > Definition nb := true.
  > Require Extraction.
  > Separate Extraction nb.
  > EOF

  $ cat >dune <<EOF
  > (rocq.extraction
  >  (prelude extr)
  >  (extracted_files extr.ml extr.mli sub/extr.ml))
  > EOF

  $ dune build 2>&1 | grep -E "^Internal error|^  \(\""
  Internal error! Please report to https://github.com/ocaml/dune/issues,
    ("Filename.of_string_exn: invalid filename", { filename = "sub/extr.ml" })
  [1]

The same with extracted_modules in older versions of the Rocq language:

  $ make_rocq_project 3.22 0.12

  $ cat >dune <<EOF
  > (rocq.extraction
  >  (prelude extr)
  >  (extracted_modules extr sub/extr))
  > EOF

  $ dune build 2>&1 | grep -E "^Internal error|^  \(\""
  Internal error! Please report to https://github.com/ocaml/dune/issues,
    ("Filename.of_string_exn: invalid filename", { filename = "sub/extr.ml" })
  [1]
