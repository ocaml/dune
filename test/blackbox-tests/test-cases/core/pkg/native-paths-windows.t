On Windows, opam gives programs directories with backslashes only. Some native
programs need this: xcopy takes a slash for the start of an option. In
opam-repository, ocaml-env-msvc64 runs xcopy like this.

  $ make_lockdir
  $ make_lockpkg config <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (write-file config.txt contents)
  >   (write-file config.install "share: [ \"config.txt\" ]")))
  > EOF
  $ make_lockpkg copy <<'EOF'
  > (version 0.0.1)
  > (depends config)
  > (build
  >  (progn
  >   (run xcopy "%{pkg:config:share}\\config.txt" "copied.txt*")
  >   (run cat copied.txt)))
  > EOF

CR: Dune only uses backslashes for the start of the path, so xcopy fails.

  $ build_pkg copy 2>&1 | grep -E 'Invalid|contents'
  Invalid number of parameters
  [1]
