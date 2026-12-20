Demonstrate how binary collisions between lock directory packages are resolved
in [Pkg_rules.lock_dir_binaries].

[all_deps] builds [Pkg.top_closure] starting from [Package.Name.Map.keys]
(alphabetical order), and [Artifacts_and_deps.of_closure] folds left with
[Filename.Map.set] (last writer wins). For two unrelated packages installing
the same binary name, the package whose name sorts later alphabetically
silently wins regardless of declaration order.

1. Two unrelated locked dependencies [a-provider] and [z-provider] installing
the same binary [mytool]:

  $ mkdir case1 && cd case1
  $ make_lockdir
  $ make_lockpkg a-provider <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (system "\| cat > mytool <<'EOI'
  >           "\| #!/bin/sh
  >           "\| echo from a-provider
  >           "\| EOI
  >   )
  >   (system "chmod +x mytool")
  >   (system "echo 'bin: [ \"mytool\" ]' > a-provider.install")))
  > EOF
  $ make_lockpkg z-provider <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (system "\| cat > mytool <<'EOI'
  >           "\| #!/bin/sh
  >           "\| echo from z-provider
  >           "\| EOI
  >   )
  >   (system "chmod +x mytool")
  >   (system "echo 'bin: [ \"mytool\" ]' > z-provider.install")))
  > EOF

  $ make_dune_project 3.26
  $ cat >> dune-project <<'EOF'
  > (package
  >  (name consumer)
  >  (allow_empty)
  >  (dir consumer)
  >  (depends z-provider a-provider))
  > EOF
  $ mkdir consumer
  $ cat > consumer/dune <<'EOF'
  > (rule
  >  (with-stdout-to out (run %{bin:mytool})))
  > EOF
  $ dune build consumer/out && cat _build/default/consumer/out
  from z-provider

Even when [a-provider] is listed after [z-provider] or before it, [z-provider]
wins because "z-provider" sorts after "a-provider":

  $ make_dune_project 3.26
  $ cat >> dune-project <<'EOF'
  > (package
  >  (name consumer)
  >  (allow_empty)
  >  (dir consumer)
  >  (depends a-provider z-provider))
  > EOF
  $ dune build consumer/out && cat _build/default/consumer/out
  from z-provider
  $ cd ..

2. Explicitly declared dependencies overriding a locked compiler binary
([ocamllex]), with one package sorting before [ocaml-compiler] ([alt-ocamllex])
and one sorting after it ([z-ocamllex]):

  $ mkdir case2 && cd case2
  $ real_ocaml_bin=$(dirname "$(command -v ocamlc)")
  $ mkdir fake-compiler
  $ {
  >   echo '#!/bin/sh'
  >   echo "real_ocaml_bin='$real_ocaml_bin'"
  >   cat <<'EOF'
  > tool=$(basename "$0")
  > if [ "$tool" = ocamllex ]; then
  >   echo "from ocaml-compiler"
  >   exit 0
  > fi
  > exec "$real_ocaml_bin/$tool" "$@"
  > EOF
  > } > fake-compiler/compiler
  $ chmod +x fake-compiler/compiler

  $ make_fake_compiler_lockdir \
  >   "ocamlc ocamlc.opt ocamldep ocamldep.opt ocamlmklib ocamlobjinfo ocamlopt ocamlopt.opt ocaml ocamllex"
  $ make_lockpkg ocaml <<'EOF'
  > (version 5.2.1)
  > (depends ocaml-base-compiler)
  > EOF
  $ make_lockpkg alt-ocamllex <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (system "\| cat > ocamllex <<'EOI'
  >           "\| #!/bin/sh
  >           "\| echo from alt-ocamllex
  >           "\| EOI
  >   )
  >   (system "chmod +x ocamllex")
  >   (system "echo 'bin: [ \"ocamllex\" ]' > alt-ocamllex.install")))
  > EOF
  $ make_lockpkg z-ocamllex <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (system "\| cat > ocamllex <<'EOI'
  >           "\| #!/bin/sh
  >           "\| echo from z-ocamllex
  >           "\| EOI
  >   )
  >   (system "chmod +x ocamllex")
  >   (system "echo 'bin: [ \"ocamllex\" ]' > z-ocamllex.install")))
  > EOF

  $ make_dune_project 3.26
  $ cat >> dune-project <<'EOF'
  > (package
  >  (name use-alt)
  >  (allow_empty)
  >  (dir use-alt)
  >  (depends ocaml alt-ocamllex))
  > (package
  >  (name use-z)
  >  (allow_empty)
  >  (dir use-z)
  >  (depends ocaml z-ocamllex))
  > EOF
  $ cat > dune <<'EOF'
  > (dirs (:standard \ fake-compiler))
  > EOF
  $ mkdir use-alt use-z
  $ cat > use-alt/dune <<'EOF'
  > (rule
  >  (with-stdout-to out (run %{bin:ocamllex})))
  > EOF
  $ cat > use-z/dune <<'EOF'
  > (rule
  >  (with-stdout-to out (run %{bin:ocamllex})))
  > EOF

In scoped packages, both explicitly declared overrides win because the compiler
packages are only used for programs that no dependency installs:

  $ dune build use-alt/out use-z/out
  $ cat _build/default/use-alt/out
  from alt-ocamllex
  $ cat _build/default/use-z/out
  from z-ocamllex
  $ cd ..
