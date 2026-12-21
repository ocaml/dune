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

  $ dune build
  File "dune", line 3, characters 35-46:
  3 |  (extracted_files extr.ml extr.mli sub/extr.ml))
                                         ^^^^^^^^^^^
  Error: "sub/extr.ml" is not a valid name for an extracted file. Extracted
  files must be in the directory of the rocq.extraction stanza.
  Hint: Use a rule to copy an extracted file to another directory.
  [1]

The same with extracted_modules in older versions of the Rocq language:

  $ make_rocq_project 3.22 0.12

  $ cat >dune <<EOF
  > (rocq.extraction
  >  (prelude extr)
  >  (extracted_modules extr sub/extr))
  > EOF

  $ dune build
  File "dune", line 3, characters 25-33:
  3 |  (extracted_modules extr sub/extr))
                               ^^^^^^^^
  Error: "sub/extr.ml" is not a valid name for an extracted file. Extracted
  files must be in the directory of the rocq.extraction stanza.
  Hint: Use a rule to copy an extracted file to another directory.
  [1]
