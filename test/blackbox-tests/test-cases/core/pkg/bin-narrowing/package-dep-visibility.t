What a (package ...) dependency makes visible. Locked [a] depends on locked
[b], which installs [btool]. Both are built natively or by an opaque recipe.
The rules live in [ws/], owned by package [main], because a directory owned by
no package sees every binary (on main too).

  $ mkdir -p _a _b native opaque
  $ (cd _a && make_dune_project_with_package 3.25 a)
  $ echo '(install (section share) (files a.txt))' >_a/dune
  $ touch _a/a.txt
  $ (cd _b && make_dune_project_with_package 3.25 b)
  $ echo '(install (section bin) (files btool))' >_b/dune
  $ printf '#!/bin/sh\necho btool ran\n' >_b/btool
  $ chmod +x _b/btool
  $ make_backend_lockdirs a "$PWD/_a"
  $ make_backend_lockdirs b "$PWD/_b"
  $ for backend in native opaque; do
  >   echo '(depends b)' >>$backend/dune.lock/a.pkg
  > done

[main] declares no dependencies. Package [ctl] declares [b].

  $ mkdir -p _ws/ws _ws/ctl
  $ cat >_ws/dune-project <<'EOF'
  > (lang dune 3.26)
  > (package (name main) (dir ws) (allow_empty))
  > (package (name ctl) (dir ctl) (allow_empty) (depends b))
  > EOF
  $ cat >_ws/ws/dune <<'EOF'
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
  $ cat >_ws/ctl/dune <<'EOF'
  > (rule (with-stdout-to static (echo %{bin-available:btool})))
  > EOF
  $ cp -R _ws/. native/
  $ cp -R _ws/. opaque/

  $ check() (
  >   cd "$1"
  >   dune build ws/none ws/static ws/path ctl/static
  >   for out in ws/none ws/static ws/path ctl/static; do
  >     echo "$out: $(cat _build/default/$out)"
  >   done
  > )

The owner does not declare a
----------------------------

Is [btool] visible without a package dependency (ws/none), and with
(deps (package a)) statically (ws/static) and through PATH (ws/path)? [ctl]
declares [b] and finds [btool]:

  $ check native
  ws/none: false
  ws/static: false
  ws/path: missing
  ctl/static: true
  $ check opaque
  ws/none: false
  ws/static: false
  ws/path: missing
  ctl/static: true

Does (deps (package a)) build [b], a package dependency carrying only
binaries? A native [b] behaves like a workspace package and is not: building
only [ws/static] in a fresh build directory leaves nothing under [.pkg/b]. An
opaque [b] is a dependency of the rule:

  $ (cd native &&
  >  rm -rf _build &&
  >  dune build ws/static &&
  >  if test -e "$(get_build_pkg_dir b)"; then echo built; else echo not built; fi)
  not built
  $ (cd opaque &&
  >  dune rules --format=json ws/static |
  >    jq_dune --arg b "$(get_build_pkg_dir b)/_install" \
  >      'rulesMatchingTarget("ws/static") | ruleHasDepFile($b)')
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
