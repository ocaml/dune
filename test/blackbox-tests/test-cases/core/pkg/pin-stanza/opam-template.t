A user may set the build command using the opam template feature. Dune builds
pinned dune projects itself, so this build command is not used.

  $ mkrepo
  $ add_mock_repo_if_needed

  $ dir=_opam_template

  $ cat >dune-project <<EOF
  > (lang dune 3.13)
  > (pin
  >  (url $PWD/$dir)
  >  (package (name opam-template)))
  > (package
  >  (name main)
  >  (depends opam-template))
  > EOF

  $ mkdir $dir
  $ cat >$dir/dune-project <<EOF
  > (lang dune 3.13)
  > (generate_opam_files true)
  > (package (allow_empty) (name opam-template))
  > EOF

  $ cat >$dir/opam-template.opam.template <<EOF
  > build: [ "echo" "run" "this" ]
  > EOF

  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - opam-template.dev
  $ dune build @pkg-install

  $ dune_cmd delete-between 'source' '^$' < "${default_lock_dir}/opam-template.dev.pkg"
  (version dev)
  
  (build
   (all_platforms ((dune))))
  
  (dev)

A template that only sets the install command keeps the default dune build:

  $ cat >$dir/opam-template.opam.template <<EOF
  > install: [ "echo" "install" "this" ]
  > EOF

  $ dune_pkg_lock_normalized
  Solution for dune.lock:
  - opam-template.dev

  $ dune_cmd delete-between 'source' '^$' < "${default_lock_dir}/opam-template.dev.pkg"
  (version dev)
  
  (build
   (all_platforms ((dune))))
  
  (dev)
