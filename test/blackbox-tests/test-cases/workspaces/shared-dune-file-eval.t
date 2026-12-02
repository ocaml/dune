Plain workspace dune files should be decoded once across contexts, while
OCaml-syntax dune files and dynamic includes still run per context.

  $ make_two_context_workspace 3.13 alt

  $ cat > dune-project <<EOF
  > (lang dune 1.11)
  > EOF

  $ cat > dune <<EOF
  > (vendored_dirs vendor)
  > (library
  >  (name foo)
  >  (no_keep_locs))
  > EOF
  $ touch foo.ml

A vendored workspace project suppresses the same decode warning in all
contexts.

  $ mkdir vendor
  $ cat > vendor/dune-project <<EOF
  > (lang dune 1.11)
  > EOF
  $ cat > vendor/dune <<EOF
  > (library
  >  (name vendored_lib)
  >  (no_keep_locs))
  > EOF
  $ touch vendor/vendored_lib.ml

An OCaml-syntax dune file still evaluates per context.

  $ mkdir script
  $ cat > script/dune <<'EOF'
  > (* -*- tuareg -*- *)
  > let () =
  >   Printf.ksprintf Jbuild_plugin.V1.send
  >     "(rule (with-stdout-to ctx.txt (echo %S)))"
  >     Jbuild_plugin.V1.context
  > EOF

A dynamic include still expands per context.

  $ mkdir -p dyn/sub
  $ cat > dyn/dune-project <<EOF
  > (lang dune 3.14)
  > EOF
  $ cat > dyn/dune <<'EOF'
  > (rule
  >  (with-stdout-to inc.dune
  >   (echo "(rule (with-stdout-to out.txt (echo %{context_name})))")))
  > EOF
  $ cat > dyn/sub/dune <<'EOF'
  > (dynamic_include ../inc.dune)
  > EOF

Building in both contexts should emit the plain dune file's decode warning
once, not once per context.

  $ dune build \
  >   _build/default/foo.cma _build/alt/foo.cma \
  >   _build/default/vendor/vendored_lib.cma _build/alt/vendor/vendored_lib.cma \
  >   _build/default/script/ctx.txt _build/alt/script/ctx.txt \
  >   _build/default/dyn/sub/out.txt _build/alt/dyn/sub/out.txt
  File "dune", line 4, characters 1-15:
  4 |  (no_keep_locs))
       ^^^^^^^^^^^^^^
  Warning: no_keep_locs is a no-op. Please delete it.
  Hint: To disable this warning, add the following to your dune-project file:
  (warnings (no_keep_locs disabled))
  File "dune", line 4, characters 1-15:
  4 |  (no_keep_locs))
       ^^^^^^^^^^^^^^
  Warning: no_keep_locs is a no-op. Please delete it.
  Hint: To disable this warning, add the following to your dune-project file:
  (warnings (no_keep_locs disabled))

  $ cat _build/default/script/ctx.txt; echo
  default
  $ cat _build/alt/script/ctx.txt; echo
  alt
  $ cat _build/default/dyn/sub/out.txt; echo
  default
  $ cat _build/alt/dyn/sub/out.txt; echo
  alt
