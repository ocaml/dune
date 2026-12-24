Linking dune-site without dune-site.plugins should not force -linkall.
There is no dynamic loading, so unused modules can be dropped.

See #11281.

  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > (using dune_site 0.1)
  > (package (name foo) (sites (share data)))
  > EOF

  $ mkdir extra
  $ cat > extra/dune <<EOF
  > (library (name extra))
  > EOF
  $ cat > extra/unused.ml <<EOF
  > let () = print_endline "unused module linked"
  > EOF
  $ cat > extra/used.ml <<EOF
  > let x = 42
  > EOF

  $ cat > dune <<EOF
  > (executable
  >  (name main)
  >  (modes byte exe)
  >  (libraries dune-site extra))
  > (generate_sites_module
  >  (module sites)
  >  (sites foo))
  > EOF
  $ cat > main.ml <<EOF
  > let () = ignore (Sites.Sites.data : string list)
  > let () = Printf.printf "%d\n" Extra.Used.x
  > EOF

The unused module is linked in:

  $ dune exec ./main.exe
  unused module linked
  42
  $ dune exec ./main.bc
  unused module linked
  42

Before lang dune 3.26, -linkall is still forced:

  $ cat > dune-project <<EOF
  > (lang dune 3.25)
  > (using dune_site 0.1)
  > (package (name foo) (sites (share data)))
  > EOF
  $ dune exec ./main.exe
  unused module linked
  42
