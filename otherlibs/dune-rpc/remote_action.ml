open Import

module Inline_file = struct
  type t =
    { path : string
    ; content : string
    ; executable : bool
    }

  let sexp =
    let open Conv in
    iso
      (triple string string bool)
      (fun (path, content, executable) -> { path; content; executable })
      (fun { path; content; executable } -> path, content, executable)
  ;;
end

module Output_target = struct
  type t =
    | Capture
    | Ignore
    | File of
        { path : string
        ; executable : bool
        }

  let sexp =
    let open Conv in
    let capture = constr "capture" unit (fun () -> Capture) in
    let ignore = constr "ignore" unit (fun () -> Ignore) in
    let file =
      constr "file" (pair string bool) (fun (path, executable) ->
        File { path; executable })
    in
    sum
      [ econstr capture; econstr ignore; econstr file ]
      (function
        | Capture -> case () capture
        | Ignore -> case () ignore
        | File { path; executable } -> case (path, executable) file)
  ;;
end

module Stderr_target = struct
  type t =
    | Same_as_stdout
    | Output of Output_target.t

  let sexp =
    let open Conv in
    let same_as_stdout = constr "same-as-stdout" unit (fun () -> Same_as_stdout) in
    let output = constr "output" Output_target.sexp (fun t -> Output t) in
    sum
      [ econstr same_as_stdout; econstr output ]
      (function
        | Same_as_stdout -> case () same_as_stdout
        | Output t -> case t output)
  ;;
end

module Request = struct
  module Ready = struct
    type t = { name : string }

    let sexp =
      let open Conv in
      record
        (Record.make (fun name -> { name })
         |> Record.field "name" (required string) ~get:(fun { name } -> name)
         |> Record.finish)
    ;;
  end

  module Exec_rule = struct
    type t =
      { run_id : int
      ; rule_digest : string
      ; output_root : string
      ; working_dir : string
      ; prog : string
      ; args : string list
      ; env : (string * string) list
      ; input_files : string list
      ; input_dirs : string list
      ; input_copies : (string * string) list
      ; input_inlines : Inline_file.t list
      ; stdout_to : Output_target.t
      ; stderr_to : Stderr_target.t
      ; output_files : string list
      ; output_directories : string list
      ; do_not_cache : bool
      ; skip_cache_lookup : bool
      }

    let sexp =
      let open Conv in
      record
        (Record.make
           (fun
               run_id
                rule_digest
                output_root
                working_dir
                prog
                args
                env
                input_files
                input_dirs
                input_copies
                input_inlines
                stdout_to
                stderr_to
                output_files
                output_directories
                do_not_cache
                skip_cache_lookup
              ->
              { run_id
              ; rule_digest
              ; output_root
              ; working_dir
              ; prog
              ; args
              ; env
              ; input_files
              ; input_dirs
              ; input_copies
              ; input_inlines
              ; stdout_to
              ; stderr_to
              ; output_files
              ; output_directories
              ; do_not_cache
              ; skip_cache_lookup
              })
         |> Record.field "run_id" (required int) ~get:(fun { run_id; _ } -> run_id)
         |> Record.field "rule_digest" (required string) ~get:(fun { rule_digest; _ } ->
           rule_digest)
         |> Record.field "output_root" (required string) ~get:(fun { output_root; _ } ->
           output_root)
         |> Record.field "working_dir" (required string) ~get:(fun { working_dir; _ } ->
           working_dir)
         |> Record.field "prog" (required string) ~get:(fun { prog; _ } -> prog)
         |> Record.field "args" (required (list string)) ~get:(fun { args; _ } -> args)
         |> Record.field
              "env"
              (required (list (pair string string)))
              ~get:(fun { env; _ } -> env)
         |> Record.field
              "input_files"
              (required (list string))
              ~get:(fun { input_files; _ } -> input_files)
         |> Record.field
              "input_dirs"
              (required (list string))
              ~get:(fun { input_dirs; _ } -> input_dirs)
         |> Record.field
              "input_copies"
              (required (list (pair string string)))
              ~get:(fun { input_copies; _ } -> input_copies)
         |> Record.field
              "input_inlines"
              (required (list Inline_file.sexp))
              ~get:(fun { input_inlines; _ } -> input_inlines)
         |> Record.field
              "stdout_to"
              (required Output_target.sexp)
              ~get:(fun { stdout_to; _ } -> stdout_to)
         |> Record.field
              "stderr_to"
              (required Stderr_target.sexp)
              ~get:(fun { stderr_to; _ } -> stderr_to)
         |> Record.field
              "output_files"
              (required (list string))
              ~get:(fun { output_files; _ } -> output_files)
         |> Record.field
              "output_directories"
              (required (list string))
              ~get:(fun { output_directories; _ } -> output_directories)
         |> Record.field "do_not_cache" (required bool) ~get:(fun { do_not_cache; _ } ->
           do_not_cache)
         |> Record.field
              "skip_cache_lookup"
              (required bool)
              ~get:(fun { skip_cache_lookup; _ } -> skip_cache_lookup)
         |> Record.finish)
    ;;

    module Completed = struct
      type t =
        { exit_code : int
        ; stdout : string
        ; stderr : string
        ; cached : bool
        ; trace_args : (string * string) list
        }

      let sexp =
        let open Conv in
        record
          (Record.make (fun exit_code stdout stderr cached trace_args ->
             { exit_code; stdout; stderr; cached; trace_args })
           |> Record.field "exit_code" (required int) ~get:(fun { exit_code; _ } ->
             exit_code)
           |> Record.field "stdout" (required string) ~get:(fun { stdout; _ } -> stdout)
           |> Record.field "stderr" (required string) ~get:(fun { stderr; _ } -> stderr)
           |> Record.field "cached" (required bool) ~get:(fun { cached; _ } -> cached)
           |> Record.field
                "trace_args"
                (required (list (pair string string)))
                ~get:(fun { trace_args; _ } -> trace_args)
           |> Record.finish)
      ;;
    end

    module Timed_out = struct
      type t =
        { stdout : string
        ; stderr : string
        }

      let sexp =
        let open Conv in
        record
          (Record.make (fun stdout stderr -> { stdout; stderr })
           |> Record.field "stdout" (required string) ~get:(fun { stdout; _ } -> stdout)
           |> Record.field "stderr" (required string) ~get:(fun { stderr; _ } -> stderr)
           |> Record.finish)
      ;;
    end

    type outcome =
      | Completed of Completed.t
      | Timed_out of Timed_out.t
      | Cancelled
      | Failed of string

    let outcome_sexp =
      let open Conv in
      let completed = constr "completed" Completed.sexp (fun x -> Completed x) in
      let timed_out = constr "timed-out" Timed_out.sexp (fun x -> Timed_out x) in
      let cancelled = constr "cancelled" unit (fun () -> Cancelled) in
      let failed = constr "failed" string (fun msg -> Failed msg) in
      sum
        [ econstr completed; econstr timed_out; econstr cancelled; econstr failed ]
        (function
          | Completed x -> case x completed
          | Timed_out x -> case x timed_out
          | Cancelled -> case () cancelled
          | Failed msg -> case msg failed)
    ;;
  end

  module Run_id_req = struct
    type t = { run_id : int }

    let sexp =
      let open Conv in
      record
        (Record.make (fun run_id -> { run_id })
         |> Record.field "run_id" (required int) ~get:(fun { run_id } -> run_id)
         |> Record.finish)
    ;;
  end

  module Cancel_build = Run_id_req
  module Finish_build = Run_id_req
end

module Decl = struct
  module Decl = Types.Decl

  let make method_ ~req ~resp =
    let v1 = Decl.Request.make_current_gen ~req ~resp ~version:1 in
    Decl.Request.make
      ~method_:(Types.Method.Name.of_string ("remote-action/" ^ method_))
      ~generations:[ v1 ]
  ;;

  let ready = make "ready" ~req:Request.Ready.sexp ~resp:Conv.unit

  let exec_rule =
    make "exec" ~req:Request.Exec_rule.sexp ~resp:Request.Exec_rule.outcome_sexp
  ;;

  let cancel_build = make "cancel-build" ~req:Request.Cancel_build.sexp ~resp:Conv.unit
  let finish_build = make "finish-build" ~req:Request.Finish_build.sexp ~resp:Conv.unit
end
