Replacing a directory target should drop mappings for its previous contents.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > first.txt
  $ echo 'let value = 43' > second.txt
  $ lookup () {
  >   cat > dune <<EOF
  > (library (name foo))
  > (rule (targets (dir gen))
  >  (deps first.txt second.txt)
  >  (action (no-infer (progn (run mkdir gen) ($1 gen/input.txt)))))
  > (rule (action (copy# gen/input.txt foo.ml)))
  > EOF
  >   dune build .merlin-conf/lib-foo foo.ml &&
  >   tail -1 _build/default/foo.ml &&
  >   query_ocaml_merlin_pp first.txt | grep -E 'ERROR|UNIT_NAME'
  > }
  $ lookup "copy# first.txt"
  let value = 42
   (UNIT_NAME foo)
  $ lookup "run cp second.txt"
  let value = 43
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))
