What a (package ...) dependency makes visible. Locked [a] depends on locked
[b], which installs [btool]. The rules live in [ws/], owned by package [main],
because a directory owned by no package sees every binary.

  $ make_lockdir
  $ make_lockpkg a <<'EOF'
  > (version 0.0.1)
  > (depends b)
  > (install (write-file %{share}/a.txt ""))
  > EOF
  $ make_lockpkg b <<'EOF'
  > (version 0.0.1)
  > (install
  >  (progn
  >   (write-file %{bin}/btool "#!/bin/sh\necho btool ran\n")
  >   (run chmod +x %{bin}/btool)))
  > EOF

[main] declares no dependencies. Package [ctl] declares [b].

  $ mkdir ws ctl
  $ cat >dune-project <<'EOF'
  > (lang dune 3.26)
  > (package (name main) (dir ws) (allow_empty))
  > (package (name ctl) (dir ctl) (allow_empty) (depends b))
  > EOF
  $ cat >ws/dune <<'EOF'
  > (rule (with-stdout-to none (echo %{bin-available:btool})))
  > (rule
  >  (deps (package a))
  >  (action (with-stdout-to static (echo %{bin-available:btool}))))
  > (rule
  >  (deps (package a))
  >  (action
  >   (with-stdout-to path
  >    (system "command -v btool >/dev/null && echo found || echo missing"))))
  > EOF
  $ cat >ctl/dune <<'EOF'
  > (rule (with-stdout-to static (echo %{bin-available:btool})))
  > EOF

The owner does not declare a
----------------------------

Is [btool] visible without a package dependency (ws/none), and with
(deps (package a)) statically (ws/static) and through PATH (ws/path)? [ctl]
declares [b] and finds [btool]:

  $ dune build ws/none ws/static ws/path ctl/static
  $ for out in ws/none ws/static ws/path ctl/static; do
  >   echo "$out: $(cat _build/default/$out)"
  > done
  ws/none: false
  ws/static: false
  ws/path: missing
  ctl/static: true

(deps (package a)) still makes [b], a package dependency carrying only
binaries, a dependency of the rule:

  $ dune rules --format=json ws/static |
  >   jq_dune --arg b "$(get_build_pkg_dir b)/_install" \
  >     'rulesMatchingTarget("ws/static") | ruleHasDepFile($b)'
  true

The owner depends on an undeclared workspace package
----------------------------------------------------

[wa] is a workspace package installing [watool]. [main] does not declare it:

  $ mkdir -p workspace/ws workspace/wa
  $ cd workspace
  $ make_lockdir
  $ cat >dune-project <<'EOF'
  > (lang dune 3.26)
  > (package (name main) (dir ws) (allow_empty))
  > (package (name wa) (dir wa) (allow_empty))
  > EOF
  $ printf '#!/bin/sh\necho watool ran\n' >wa/watool
  $ chmod +x wa/watool
  $ echo '(install (package wa) (section bin) (files watool))' >wa/dune
  $ cat >ws/dune <<'EOF'
  > (rule (alias wa) (deps (package wa)) (action (run watool)))
  > EOF

Does (run watool) resolve statically through (deps (package wa))?

  $ dune build @ws/wa
  File "ws/dune", line 1, characters 50-56:
  1 | (rule (alias wa) (deps (package wa)) (action (run watool)))
                                                        ^^^^^^
  Error: Program watool not found in the tree or in PATH
   (context: default)
  Hint: add a dependency on the package installing "watool" to this package
  [1]
  $ cd ..
