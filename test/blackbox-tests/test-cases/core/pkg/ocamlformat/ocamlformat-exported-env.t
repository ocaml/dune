Changing an export from a locked formatter's dependency should invalidate
formatting even when the source, configuration and executable are unchanged.

  $ mkrepo
  $ make_dune_project 3.26
  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (path "$dev_tool_lock_dir")
  >  (repositories mock))
  > (lock_dir
  >  (repositories mock))
  > EOF
  $ mkpkg ocamlformat 0.26.2 <<'EOF'
  > depends: [ "style" ]
  > install: [
  >   [ "sh" "-c" "echo '#!/bin/sh' > %{bin}%/ocamlformat" ]
  >   [ "sh" "-c" "echo 'echo \"(* $FMT_STYLE *)\"' >> %{bin}%/ocamlformat" ]
  >   [ "sh" "-c" "chmod +x %{bin}%/ocamlformat" ]
  > ]
  > EOF
  $ set_style() {
  >   mkpkg style <<EOF
  > setenv: [ FMT_STYLE = "$1" ]
  > EOF
  > }
  $ echo 'version=0.26.2' >.ocamlformat
  $ echo '(* red *)' >cached.ml
  $ set_style red
  $ dune build @fmt
  $ exe=$(dune tools which ocamlformat)
  $ cp "$exe" old-formatter

The cached file is still accepted after the style changes to blue.

  $ set_style blue
  $ dune build @fmt
  $ cmp "$exe" old-formatter

A new file with identical contents gets the blue correction in the same build.

  $ cp cached.ml new.ml
  $ dune build @fmt
  File "new.ml", line 1, characters 0-0:
  --- new.ml
  +++ new.ml.corrected
  @@ -1 +1 @@
  -(* red *)
  +(* blue *)
  [1]
