A malformed line ends the sequence of leading line directives. The
reference to input.txt on the next line is not evidence of a copy.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 1' > input.txt
  $ cat > replacement.txt <<EOF
  > # 1 "other.txt" junk "extra"
  > # 1 "input.txt"
  > let value = 2
  > EOF
  $ lookup () {
  >   echo "(library (name foo)) (rule (action $1))" > dune
  >   dune build .merlin-conf/lib-foo foo.ml &&
  >   query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
  > }
  $ replace='(with-stdout-to foo.ml (cat replacement.txt))'
  $ lookup "$replace"
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ cp _build/default/foo.ml _original

After a copy# to foo.ml, Merlin still associates input.txt with the
same replacement file.

  $ lookup '(copy# input.txt foo.ml)'
   (UNIT_NAME foo)
  $ lookup "$replace"
   (UNIT_NAME foo)
  $ diff _original _build/default/foo.ml
