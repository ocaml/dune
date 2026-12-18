Which opaque locked packages a library lookup builds. A package built by its
recipe only reveals its libraries once it is installed, so looking in one
means building it.

  $ make_lockdir
  $ (make_dune_project 3.26)

[first] installs a library of its own name:

  $ make_lockpkg first <<'EOF'
  > (version 1.0)
  > (build
  >  (progn
  >   (run echo built first)
  >   (write-file first.ml "let v = \"first\"")
  >   (run ocamlc -a -o first.cma first.ml)
  >   (run ocamlopt -a -o first.cmxa first.ml)
  >   (write-file META "archive(byte) = \"first.cma\"\narchive(native) = \"first.cmxa\"\n")
  >   (write-file first.install "lib: [ \"META\" \"first.cmi\" \"first.cma\" \"first.cmx\" \"first.cmxa\" \"first.a\" ]")))
  > EOF

[second] installs a library under another name, [mismatch]:

  $ make_lockpkg second <<'EOF'
  > (version 1.0)
  > (build
  >  (progn
  >   (run echo built second)
  >   (run mkdir mismatch)
  >   (write-file mismatch.ml "let v = \"mismatch\"")
  >   (run ocamlc -a -o mismatch.cma mismatch.ml)
  >   (run ocamlopt -a -o mismatch.cmxa mismatch.ml)
  >   (write-file META "archive(byte) = \"mismatch.cma\"\narchive(native) = \"mismatch.cmxa\"\n")
  >   (write-file second.install "lib_root: [ \"META\" {\"mismatch/META\"} \"mismatch.cmi\" {\"mismatch/mismatch.cmi\"} \"mismatch.cma\" {\"mismatch/mismatch.cma\"} \"mismatch.cmx\" {\"mismatch/mismatch.cmx\"} \"mismatch.cmxa\" {\"mismatch/mismatch.cmxa\"} \"mismatch.a\" {\"mismatch/mismatch.a\"} ]")))
  > EOF

[other] installs no library:

  $ make_lockpkg other <<'EOF'
  > (version 1.0)
  > (build (run echo built other))
  > EOF

  $ try() {
  >   rm -rf _build
  >   echo "(executable (name main) (libraries $1))" > dune
  >   dune build ./main.exe 2>&1 | sort
  > }

A library of the compiler:

  $ echo 'let _ = Unix.getpid' > main.ml
  $ try unix
  built first
  built other
  built second

A library named after its package:

  $ echo 'let _ = First.v' > main.ml
  $ try first
  built first
  built other
  built second

A library whose name differs from its package needs the scan:

  $ echo 'let _ = Mismatch.v' > main.ml
  $ try mismatch
  built second

So does a library that nothing provides:

  $ rm main.ml
  $ touch main.with.ml main.without.ml
  $ try '(select main.ml from (absent -> main.with.ml) (-> main.without.ml))'
  built first
  built other
  built second
