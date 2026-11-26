A rule that depends on (package a) can use the libraries that a's libraries
require from other locked packages. Here locked a installs library a, which
requires library c installed by locked c, and a depends on c. Both lock
packages match their dune packages, so both are mounted and built natively.

Pinned: the program links against a and c, and the rule depends on c's
installed archive although only a is requested.

  $ make_dune_project 3.26
  $ make_lockdir
  $ sources="$TMPDIR/sources"
  $ mkdir -p "$sources/a" "$sources/c"
  $ printf '(lang dune 3.24)\n(package (name a))\n' >"$sources/a/dune-project"
  $ echo '(library (public_name a) (modes byte) (libraries c))' \
  >   >"$sources/a/dune"
  $ echo 'let value = C.value + 1' >"$sources/a/a.ml"
  $ printf '(lang dune 3.24)\n(package (name c))\n' >"$sources/c/dune-project"
  $ echo '(library (public_name c) (modes byte))' >"$sources/c/dune"
  $ echo 'let value = 41' >"$sources/c/c.ml"
  $ make_lockpkg c <<EOF
  > (version 0.0.1)
  > (source (copy "$sources/c"))
  > (build (run dune build @install --promote-install-files))
  > EOF
  $ make_lockpkg a <<EOF
  > (version 0.0.1)
  > (depends c)
  > (source (copy "$sources/a"))
  > (build (run dune build @install --promote-install-files))
  > EOF

  $ echo 'let () = Printf.printf "%d\n" A.value' >main.ml
  $ cat >dune <<'EOF'
  > (rule
  >  (targets main.exe)
  >  (deps main.ml (package a))
  >  (action (run ocamlfind ocamlc -package a -linkpkg -o main.exe main.ml)))
  > EOF
  $ dune build main.exe
  $ _build/default/main.exe
  42
  $ dune rules --format=json main.exe | jq_dune --arg c lib/c/c.cma \
  > 'rulesMatchingTarget("main.exe") | { c: ruleHasDepFile($c) }'
  {
    "c": true
  }
