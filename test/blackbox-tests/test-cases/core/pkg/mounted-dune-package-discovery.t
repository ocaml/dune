A JavaScript executable selects a compiler for its build. Compiling its library
dependencies must not silently switch to an ambient compiler. Fake compilers
make selection observable without depending on a particular JSOO version.

  $ mkdir js-compiler-scope
  $ cd js-compiler-scope
  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (package
  >  (name main)
  >  (dir .)
  >  (depends foo js_of_ocaml-compiler))
  > EOF
  $ echo '(executable (name main) (modes js) (libraries foo))' > dune
  $ echo 'let () = print_int Foo.value' > main.ml
  $ mkdir -p _workspace/foo _workspace/compiler _ambient
  $ cp dune-project dune main.ml _workspace/
  $ (cd _workspace/foo && make_dune_project_with_package 3.25 foo)
  $ echo '(library (public_name foo))' > _workspace/foo/dune
  $ echo 'let value = 42' > _workspace/foo/foo.ml
  $ (cd _workspace/compiler && make_dune_project_with_package 3.25 js_of_ocaml-compiler)
  $ cat > _workspace/compiler/dune <<'EOF'
  > (executable
  >  (name driver)
  >  (public_name js_of_ocaml)
  >  (package js_of_ocaml-compiler))
  > EOF
  $ cat > _workspace/compiler/driver.ml <<'EOF'
  > let () =
  >   match Array.to_list Sys.argv with
  >   | [_; "--version"] -> print_endline "4.0.0"
  >   | args ->
  >     let rec output = function
  >       | "-o" :: path :: _ ->
  >         let out = open_out path in
  >         output_string out "selected JS compiler\n";
  >         close_out out
  >       | _ :: rest -> output rest
  >       | [] -> exit 1
  >     in
  >     output args
  > EOF
  $ (cd _ambient && make_dune_project_with_package 3.25 ambient)
  $ cat > _ambient/dune <<'EOF'
  > (executable (name wrong) (public_name js_of_ocaml) (package ambient))
  > EOF
  $ echo 'let () = prerr_endline "ambient JS compiler"; exit 1' > _ambient/wrong.ml
  $ (cd _ambient && dune build --root . @install)
  $ export PATH="$PWD/_ambient/_build/install/default/bin:$PATH"
  $ (cd _workspace && make_lockdir)
  $ (cd _workspace && dune build --root . main.bc.js)
  $ cat _workspace/_build/default/main.bc.js
  selected JS compiler
  $ make_lockdir
  $ make_dune_source_lockpkg native foo "$PWD/_workspace/foo"
  $ make_dune_source_lockpkg native js_of_ocaml-compiler "$PWD/_workspace/compiler"
  $ dune build main.bc.js
  $ cat _build/default/main.bc.js
  selected JS compiler

An optional linter in a library directory must not make binary discovery
re-enter that library's rules. The package itself is legitimately visible;
finding its declared tools does not require enumerating its library installs.

  $ mkdir ../native-binary-inventory
  $ cd ../native-binary-inventory
  $ mkdir -p _source/src _source/tools
  $ (cd _source && make_dune_project_with_package 3.26 foo)
  $ cat > _source/src/dune <<'EOF'
  > (library (public_name foo))
  > (rule
  >  (alias runtest)
  >  (enabled_if %{bin-available:missing-native-linter})
  >  (action (run false)))
  > (rule
  >  (with-stdout-to available (echo %{bin-available:missing-native-linter})))
  > EOF
  $ echo 'let value = 42' > _source/src/foo.ml
  $ cat > _source/tools/dune <<'EOF'
  > (install (section bin) (files (tool.sh as scoped-native-tool)))
  > EOF
  $ cat > _source/tools/tool.sh <<'EOF'
  > #!/bin/sh
  > echo native tool
  > EOF
  $ chmod +x _source/tools/tool.sh
  $ cat > _source/dune <<'EOF'
  > (rule (with-stdout-to tool-output (run %{bin:scoped-native-tool})))
  > EOF

The mounted copy finds its declared native binaries. An unsuccessful lookup
must not fall back to enumerating foo's library installation entries.

  $ make_dune_project 3.26
  $ make_lockdir
  $ make_dune_source_lockpkg native foo "$PWD/_source"
  $ make_lockpkg unrelated <<'EOF'
  > (version 1.0)
  > (build (run false))
  > EOF
  $ dune build $pkg_root/foo/{src/foo.cma,src/available,tool-output}
  $ cat _build/default/.pkg/foo/src/available
  false
  $ cat _build/default/.pkg/foo/tool-output
  native tool

A declared opaque dependency must still be searched when no native declaration
matches. That fallback must not enumerate the native library's installs either.

  $ make_lockpkg provider <<'EOF'
  > (version 1.0)
  > (install
  >  (progn
  >   (write-file %{bin}/scoped-opaque-tool "#!/bin/sh\necho opaque tool")
  >   (run chmod +x %{bin}/scoped-opaque-tool)))
  > EOF
  $ echo '(depends provider)' | append_to_lockpkg foo
  $ cat >> _source/dune <<'EOF'
  > (rule (with-stdout-to opaque-output (run %{bin:scoped-opaque-tool})))
  > EOF
  $ dune build _build/default/.pkg/foo/opaque-output
  $ cat _build/default/.pkg/foo/opaque-output
  opaque tool

Workspace and imported native dependencies belong to one package-set layout.
Opaque dependencies retain their producer prefixes; unrelated native packages
must not contribute singleton layouts to the context environment.

  $ mkdir ../package-set-layout
  $ cd ../package-set-layout
  $ make_lockdir
  $ make_dune_project_with_package 3.26 local
  $ mkdir local
  $ echo '(library (public_name local))' > local/dune
  $ echo 'let value = 1' > local/local.ml
  $ for package in alpha beta unused; do
  >   mkdir "_$package"
  >   printf '(lang dune 3.25)\n(package (name %s))\n' "$package" > "_$package/dune-project"
  >   printf '(library (public_name %s))\n' "$package" > "_$package/dune"
  >   echo 'let value = 2' > "_$package/$package.ml"
  >   make_dune_source_lockpkg native "$package" "$PWD/_$package"
  > done
  $ cat >> _unused/dune <<'EOF'
  > (rule (target unavailable) (action (run false)))
  > (install (section share) (files unavailable))
  > EOF
  $ cat >> dune.lock/alpha.pkg <<'EOF'
  > (exported_env
  >  (= ALPHA_LIB %{pkg-self:lib}))
  > EOF
  $ make_lockpkg opaque <<'EOF'
  > (version 1.0)
  > (install (write-file %{pkg-self:lib}/payload opaque))
  > EOF
  $ cat > dune <<'EOF'
  > (rule
  >  (targets paths libraries)
  >  (deps (package local) (package alpha) (package beta) (package opaque))
  >  (action
  >   (progn
  >    (with-stdout-to paths (run sh -c "test -f \"$ALPHA_LIB/alpha.cmi\" && printf '%s\n' \"$OCAMLPATH\""))
  >    (with-stdout-to libraries (run ocamlfind query alpha beta local)))))
  > (rule
  >  (target reversed)
  >  (deps (package opaque) (package beta) (package alpha) (package local))
  >  (action
  >   (with-stdout-to %{target} (run ocamlfind query alpha beta local))))
  > EOF
  $ dune build paths libraries reversed
  $ cmp _build/default/libraries _build/default/reversed

Unused is not installed:

  $ test ! -e _build/default/.pkg/unused/unused.cma
  $ test -f _build/default/.pkg/opaque/_install/lib/opaque/payload

A nested Dune can consume the same set, and changes to a native dependency
invalidate its output without using an opaque recipe or installing unused.

  $ mkdir consumer
  $ echo '(lang dune 3.25)' > consumer/dune-project
  $ echo '(executable (name main) (libraries alpha beta local))' > consumer/dune
  $ echo 'let () = Printf.printf "%d\n" (Alpha.value + Beta.value + Local.value)' > consumer/main.ml
  $ cat >> dune <<'EOF'
  > (rule
  >  (target nested)
  >  (deps (package alpha) (package local) (package beta) (source_tree consumer))
  >  (action
  >   (with-stdout-to %{target}
  >    (chdir consumer (run %{bin:dune} exec ./main.exe)))))
  > EOF
  $ dune build nested
  $ cat _build/default/nested
  5
  $ echo 'let value = 20' > _beta/beta.ml
  $ dune build nested
  $ cat _build/default/nested
  23
  $ test ! -e _build/default/.pkg/unused/unused.cma

Materialising another native package separately must not make its library
visible through the environment of the original package set.

  $ echo '(library (public_name unused))' > _unused/dune
  $ cat >> dune <<'EOF'
  > (rule
  >  (target installed-unused)
  >  (deps (package unused))
  >  (action (write-file %{target} installed)))
  > (rule
  >  (target unused-visible)
  >  (deps (package local) (package alpha) (package beta))
  >  (action
  >   (with-stdout-to %{target}
  >    (run sh -c "if ocamlfind query unused >/dev/null 2>&1; then echo yes; else echo no; fi"))))
  > EOF
  $ dune build installed-unused
  $ dune build unused-visible
  $ cat _build/default/unused-visible
  no
