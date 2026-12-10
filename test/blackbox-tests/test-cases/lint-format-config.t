Correction formatting must use the configuration beside the source file, even
when include_subdirs puts the library stanza in a parent directory. Use a lint
PPX that replaces integer addition with 42, and a fake OCamlFormat that shows
how dune runs it: the directory, the arguments, and the configuration files it
can see from there. Which configuration OCamlFormat then picks is its own
business.

  $ make_dune_project 3.26
  $ echo '(format_generated_corrections true)' >> dune-project
  $ cp -RL lint.t/correct_static_add .
  $ mkdir -p lib/subdir
  $ cat > lib/dune <<'EOF'
  > (include_subdirs unqualified)
  > (library
  >  (name test)
  >  (lint (pps correct_static_add)))
  > EOF
  $ echo 'profile = conventional' > .ocamlformat
  $ echo 'disable = true' > lib/subdir/.ocamlformat
  $ echo 'let   answer=1+2' > lib/subdir/add.ml

  $ mkdir bin
  $ cat > bin/ocamlformat <<'EOF'
  > #!/usr/bin/env bash
  > rel() { local r=${1##*/default}; r=${r#/}; echo "${r:-.}"; }
  > echo "ocamlformat in $(rel "$PWD") with: $*" >&2
  > p=$PWD
  > while :; do
  >   [ -f "$p/.ocamlformat" ] &&
  >     echo "  $(rel "$p")/.ocamlformat: $(cat "$p/.ocamlformat")" >&2
  >   case $p in */default) break ;; esac
  >   p=$(dirname "$p")
  > done
  > EOF
  $ chmod +x bin/ocamlformat
  $ export PATH="$PWD/bin:$PATH"

  $ dune build @lib/lint
  ocamlformat in lib/subdir with: --impl --inplace --name add.ml add.ml.lint-corrected
    lib/subdir/.ocamlformat: disable = true
    ./.ocamlformat: profile = conventional
  File "lib/subdir/add.ml", line 1, characters 0-0:
  --- lib/subdir/add.ml
  +++ lib/subdir/add.ml.lint-corrected
  @@ -1 +1 @@
  -let   answer=1+2
  +let   answer=42
  [1]

Changing the nested configuration reruns the formatter, which sees the new
contents.

  $ echo 'disable = false' > lib/subdir/.ocamlformat
  $ dune build @lib/lint
  ocamlformat in lib/subdir with: --impl --inplace --name add.ml add.ml.lint-corrected
    lib/subdir/.ocamlformat: disable = false
    ./.ocamlformat: profile = conventional
  File "lib/subdir/add.ml", line 1, characters 0-0:
  --- lib/subdir/add.ml
  +++ lib/subdir/add.ml.lint-corrected
  @@ -1 +1 @@
  -let   answer=1+2
  +let   answer=42
  [1]
