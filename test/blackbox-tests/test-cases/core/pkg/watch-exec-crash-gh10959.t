Repro `dune exec --watch` crash with pkg management

  $ make_external_mypkg_lib_source 'let x = "hello"'

Now we set up a lock file with this package and then attempt to use it:

  $ make_dune_project 3.26

  $ make_lockdir
  $ make_lockpkg mypkg <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/external_sources))
  > (build
  >   (run dune build --release --promote-install-file=true . @install))
  > EOF

  $ cat >dune <<EOF
  > (dirs (:standard \ external_sources))
  > (executable
  >  (name x)
  >  (libraries mypkg.lib))
  > EOF

  $ cat >x.ml <<EOF
  > let () = print_endline Test_lib.x
  > EOF

  $ dune exec -w ./x.exe > output.log 2>&1 &
  $ DUNE_PID=$!

  $ wait_for_rpc_server
  $ wait_for_line_with_timeout output.log '^hello$' 1000
  $ wait_for_line_with_timeout output.log 'Success, waiting for filesystem changes\.\.\.' 1000

  $ cat output.log | sort
  Success, waiting for filesystem changes...
  hello
  $ stop_dune_quiet
