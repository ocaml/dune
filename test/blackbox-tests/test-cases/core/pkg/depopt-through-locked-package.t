A locked package depends on a workspace package whose optional dependency is
locked. The workspace package's own rules see the depopt, so its library is
built with it.

Workspace package [ws] has (depopts dopt) and its library selects on the
library of [dopt]. Package [top] depends on the locked [lk], which depends on
[ws]:

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name ws) (dir ws) (depopts dopt))
  > (package (name top) (dir top) (allow_empty) (depends lk))
  > EOF
  $ mkdir ws top
  $ cat > ws/dune <<EOF
  > (library
  >  (public_name ws)
  >  (modes byte)
  >  (libraries
  >   (select impl.ml from
  >    (dopt -> impl.with.ml)
  >    (-> impl.without.ml))))
  > EOF
  $ echo 'let x = Dopt.value' > ws/impl.with.ml
  $ echo 'let x = "without dopt"' > ws/impl.without.ml

[dopt] installs a library:

  $ make_lockdir
  $ sources="$TMPDIR/package_sources"
  $ mkdir -p "$sources/dopt" "$sources/lk"
  $ cat >"$sources/dopt/dune-project" <<'EOF'
  > (lang dune 3.26)
  > (package (name dopt))
  > EOF
  $ cat >"$sources/dopt/dune" <<'EOF'
  > (library (public_name dopt) (modes byte))
  > EOF
  $ echo 'let value = "with dopt"' >"$sources/dopt/dopt.ml"
  $ make_lockpkg dopt <<EOF
  > (version 0.0.1)
  > (source (copy "$sources/dopt"))
  > (build (run dune build @install --promote-install-files))
  > EOF

[lk] links against [ws] with ocamlfind and runs the result; the [select] of
[ws] is resolved by the rules of [ws]. A failed link is recorded rather than
failing the build:

  $ echo 'let () = print_endline Ws.Impl.x' >"$sources/lk/main.ml"
  $ make_lockpkg lk <<EOF
  > (version 0.0.1)
  > (depends ws)
  > (source (copy "$sources/lk"))
  > (build
  >  (progn
  >   (system "ocamlfind ocamlc -package ws -linkpkg -o main.exe main.ml && ./main.exe > result || echo link failed > result")
  >   (system "echo 'share: [ \"result\" ]' > lk.install")))
  > EOF

  $ build_pkg lk 2>&1 | head -30
  $ cat _build/default/.pkg/lk/_install/share/lk/result
  with dopt
