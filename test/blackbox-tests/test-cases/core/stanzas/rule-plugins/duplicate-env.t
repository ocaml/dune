A rule plugin returning an (env ...) stanza in a directory that already has a
static (env ...) stanza must produce a clean User_error rather than crashing
with Code_error "multiple env stanzas in directory".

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
  >  (name gen)
  >  (executable ./rules.exe))
  > EOF
  $ cat > plugin/rules.ml <<'EOF'
  > open Dune_rules_plugin_lwt
  > let () =
  >   Lwt_main.run
  >     (run (fun _ ->
  >        Lwt.return
  >          [ Sexp.parse_single "(env (_ (flags :standard -w -a)))" ]))
  > EOF
  $ cat > use/dune <<'EOF'
  > (env (_ (flags :standard)))
  > (plugin.gen)
  > EOF

  $ dune build use
  Internal error! Please report to https://github.com/ocaml/dune/issues,
  providing the file _build/trace.csexp, if possible. This includes build
  commands, message logs, and file paths.
  Description:
    ("multiple env stanzas in directory", { dir = In_build_dir "default/use" })
  Raised at Stdune__Code_error.raise in file
    "otherlibs/stdune/src/code_error.ml", line 10, characters 30-62
  Called from Fiber__Scheduler.exec in file "src/fiber/src/scheduler.ml", line
    114, characters 11-18
  -> required by ("check-rules-are-descendant", ())
  -> required by ("load-dir", In_build_dir "default/use")
  
  I must not crash.  Uncertainty is the mind-killer. Exceptions are the
  little-death that brings total obliteration.  I will fully express my cases. 
  Execution will pass over me and through me.  And when it has gone past, I
  will unwind the stack along its path.  Where the cases are handled there will
  be nothing.  Only I will remain.
  [1]
