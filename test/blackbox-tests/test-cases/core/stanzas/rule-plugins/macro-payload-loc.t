A malformed macro synthesized by a rule plugin must not produce an inverted
character range in Template.Pform.payload_loc.

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (using plugin 0.1)
  > EOF
  $ mkdir plugin use
  $ cat > plugin/dune <<'EOF'
  > (executable
  >  (name rules)
  >  (libraries dune-rules-plugin-lwt lwt.unix))
  > (plugin
  >  (name a)
  >  (executable ./rules.exe))
  > EOF
  $ cat > plugin/rules.ml <<'EOF'
  > open Dune_rules_plugin_lwt
  > let () =
  >   Lwt_main.run
  >     (run (fun _ ->
  >        Lwt.return
  >          [ Sexp.parse_single
  >              "(rule (target x) (action (echo %{lib-private:foo})))"
  >          ]))
  > EOF
  $ cat > use/dune <<'EOF'
  > (plugin.a)
  > EOF

  $ dune build use/x
  Error: exception Invalid_argument("Bytes.create")
  Raised by primitive operation at Stdlib__Bytes.make in file "bytes.ml", line
    42, characters 10-18
  Called from Stdlib__String.make in file "string.ml", line 36, characters 2-12
  Called from Stdune__Loc.pp_file_excerpt.pp_file_excerpt in file
    "otherlibs/stdune/src/loc.ml", line 79, characters 53-74
  Called from Stdune__Loc.pp_file_excerpt.pp_file_excerpt in file
    "otherlibs/stdune/src/loc.ml", lines 74-80, characters 6-23
  Called from Stdune__Loc.pp in file "otherlibs/stdune/src/loc.ml", line 161,
    characters 5-72
  Called from Stdune__Console.Backend.Dumb_no_flush.print_user_message.(fun) in
    file "otherlibs/stdune/src/console.ml", line 48, characters 40-52
  Called from Stdune__Console.Backend.Dumb_no_flush.print_user_message in file
    "otherlibs/stdune/src/console.ml", lines 47-48, characters 6-53
  Called from Stdune__Console.Backend.flush_backend.print_user_message in file
    "otherlibs/stdune/src/console.ml", line 26, characters 8-30
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Dune_engine__Build_system.run_with_error_collection.f.(fun) in
    file "src/dune_engine/build_system.ml", line 1433, characters 13-35
  Called from Fiber__Scheduler.exec in file "src/fiber/src/scheduler.ml", line
    122, characters 11-14
  
  I must not crash.  Uncertainty is the mind-killer. Exceptions are the
  little-death that brings total obliteration.  I will fully express my cases. 
  Execution will pass over me and through me.  And when it has gone past, I
  will unwind the stack along its path.  Where the cases are handled there will
  be nothing.  Only I will remain.
  [1]
