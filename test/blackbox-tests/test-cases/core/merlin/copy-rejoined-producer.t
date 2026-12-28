Split a rule without changing the contents of foo.ml, then restore the
original rule. The workspace cache reuses both outputs, but Merlin loses
the mapping from input.txt to foo.ml.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > input.txt
  $ lookup () { query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'; }
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (progn (write-file a "") (copy# input.txt foo.ml))))
  > (rule (action (write-file marker "")))
  > EOF
  $ dune build .merlin-conf/lib-foo foo.ml
  $ lookup
   (UNIT_NAME foo)

Rebuild only the second target, this time with a plain copy.

  $ cp _build/default/foo.ml saved.txt
  $ mv dune _original
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (write-file a "")))
  > (rule (action (copy saved.txt foo.ml)))
  > EOF
  $ dune build foo.ml
  $ diff saved.txt _build/default/foo.ml
  $ lookup
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))

The original copy# action is not rerun. Check the mapping both before and
after requesting an unrelated target.

  $ mv dune _split
  $ mv _original dune
  $ DUNE_TRACE=action dune build foo.ml
  $ trace_jq '.[] | select(.args.name == "copy-line-directive") | .args.name'
  $ lookup
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ dune build marker
  $ lookup
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ dune build foo.ml
  $ lookup
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))

Switch back to the plain copy, whose output is still byte-for-byte identical.

  $ mv dune _original
  $ mv _split dune
  $ dune build foo.ml
  $ lookup
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))

Removing a former sibling must not force a separate producer to run again.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (progn (run echo standalone) (with-stdout-to foo.ml (cat saved.txt)))))
  > EOF
  $ cp dune _standalone
  $ echo '(rule (action (write-file a "")))' >> dune
  $ dune build foo.ml
  standalone
  $ lookup
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ mv _original dune
  $ dune build foo.ml
  $ lookup
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ mv _standalone dune
  $ dune build foo.ml
  $ test ! -e _build/default/a
  $ lookup
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
