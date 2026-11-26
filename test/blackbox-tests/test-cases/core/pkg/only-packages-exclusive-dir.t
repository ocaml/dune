Building with --only-packages in a workspace with an active lock directory and
(package (dir ...)).

Only_packages removes package `a` from Dune_load.packages, while the private
library `helper` in `pkg_a` stays unmasked and Dune_project.exclusive_package
still resolves `pkg_a` to `a`. Compiling `helper` forces
Expander.visible_packages, which looks up `a`. This is an error for the user,
not an internal one.

  $ mkdir -p dune.lock pkg_a pkg_b
  $ cat > dune-project <<EOF
  > (lang dune 3.21)
  > (package (name a) (dir pkg_a))
  > (package (name b) (dir pkg_b))
  > EOF
  $ cat > dune.lock/lock.dune <<EOF
  > (lang package 0.1)
  > EOF
  $ cat > pkg_a/dune <<EOF
  > (library (name helper))
  > EOF
  $ cat > pkg_a/helper.ml <<EOF
  > let x = 42
  > EOF
  $ cat > pkg_b/dune <<EOF
  > (executable
  >  (name main)
  >  (public_name main)
  >  (package b)
  >  (modes byte)
  >  (libraries helper))
  > EOF
  $ cat > pkg_b/main.ml <<EOF
  > let () = Printf.printf "%d\n" Helper.x
  > EOF

  $ dune build --only-packages b pkg_b/main.bc
  Error: Package a does not exist
  -> required by _build/default/pkg_a/.helper.objs/byte/helper.cmi
  -> required by _build/default/pkg_b/.main.eobjs/byte/dune__exe__Main.cmo
  -> required by _build/default/pkg_b/main.bc
  [1]
