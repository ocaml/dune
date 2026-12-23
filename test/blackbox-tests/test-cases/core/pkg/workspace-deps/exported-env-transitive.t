Transitive `exported_env` with workspace dependencies:
- Expanding `exported_env` of `l2` (which depends on `l1` -> `ws1`) when it
references `%{pkg-self:...}` or `%{pkg:ws1:...}` must not force building `l1`
during package resolution (which would cycle through `Context.base_env`).
- When `l1` (depending on `ws1`) exports `%{pkg:ws1:share}` (under layout H1)
and `l2` depends on `l1` and `ws2` (layout H2 != H1), `l2`'s sandboxed build
must still have access to files under `$WS1_SHARE`.

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws1))
  > (package (name ws2))
  > (package (name app) (depends l2))
  > EOF

  $ mkdir ws1 ws2 app
  $ cat > ws1/dune <<EOF
  > (install (section share) (package ws1) (files hello.txt))
  > EOF
  $ echo "hello-from-ws1" > ws1/hello.txt

  $ cat > ws2/dune <<EOF
  > (install (section share) (package ws2) (files world.txt))
  > EOF
  $ echo "hello-from-ws2" > ws2/world.txt

  $ make_lockdir
  $ make_lockpkg l1 <<EOF
  > (version 0.0.1)
  > (depends ws1)
  > (exported_env
  >  (= WS1_SHARE %{pkg:ws1:share}))
  > EOF
  $ make_lockpkg l2 <<EOF
  > (version 0.0.1)
  > (depends l1 ws2)
  > (exported_env
  >  (= L2_SELF %{pkg-self:share})
  >  (= L2_WS1 %{pkg:ws1:share}))
  > (build
  >  (system "cat \$WS1_SHARE/hello.txt > out.txt"))
  > (install
  >  (system "mkdir -p %{share}/l2 && cp out.txt %{share}/l2/"))
  > EOF

  $ cat > app/dune <<EOF
  > (rule
  >  (alias check)
  >  (deps (package l2))
  >  (action (system "cat %{env:WS1_SHARE=missing}/hello.txt")))
  > EOF

  $ dune build @check 2>&1 | censor
  hello-from-ws1
  $ cat _build/_private/default/.pkg/l2/target/share/l2/out.txt
  hello-from-ws1

Also check `l2.exported_env` referencing section dirs (`%{pkg:l1:share}`) and
built-in vars (`%{pkg:l1:installed}`) of a locked dependency `l1` that depends
on a workspace package:

  $ make_lockpkg l2 <<EOF
  > (version 0.0.1)
  > (depends l1 ws2)
  > (exported_env
  >  (= L2_L1_SHARE %{pkg:l1:share})
  >  (= L2_L1_INSTALLED %{pkg:l1:installed}))
  > (build
  >  (system "cat \$WS1_SHARE/hello.txt > out.txt"))
  > (install
  >  (system "mkdir -p %{share}/l2 && cp out.txt %{share}/l2/"))
  > EOF
  $ cat > app/dune <<EOF
  > (rule
  >  (alias check)
  >  (deps (package l2))
  >  (action (echo "l1_installed=%{env:L2_L1_INSTALLED=missing}\n")))
  > EOF

  $ dune build @check 2>&1 | censor
  Error: Dependency cycle between:
     loading the OCaml compiler for context "default"
  -> _build/_private/default/.pkg/l1/target/cookie
  -> Computing closure for package "l2"
  -> - package l2
  -> lock directory environment for context "default"
  -> base environment for context "default"
  -> loading findlib for context "default"
  -> loading the OCaml compiler for context "default"
  [1]
