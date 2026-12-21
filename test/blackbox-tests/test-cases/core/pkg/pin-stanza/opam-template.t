A user may set the build command using the opam template feature. Locking reads
the opam file that would be generated for a pinned dune project with a
template, so this build command is used.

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
  $ build_pkg opam-template
  run this

  $ dune_cmd delete-between 'source' '^$' < "${default_lock_dir}/opam-template.dev.pkg"
  (version dev)
  
  (build
   (all_platforms ((action (run echo run this)))))
  
  (depends
   (all_platforms (dune)))
  
  (dev)

A template that only sets the install command keeps the default dune build. The
dependency on dune comes from the generated opam file:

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
  
  (depends
   (all_platforms (dune)))
  
  (dev)
