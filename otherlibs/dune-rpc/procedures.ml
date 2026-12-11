open Import
open Types
open Exported_types

module Public = struct
  module Ping = struct
    let v1 = Decl.Request.make_current_gen ~req:Conv.unit ~resp:Conv.unit ~version:1

    let decl =
      Decl.Request.make ~method_:(Method.Name.of_string "ping") ~generations:[ v1 ]
    ;;
  end

  module Diagnostics = struct
    let v1 =
      Decl.Request.make_gen
        ~version:1
        ~req:Conv.unit
        ~resp:(Conv.list Diagnostics_v1.sexp)
        ~upgrade_req:Fun.id
        ~downgrade_req:Fun.id
        ~upgrade_resp:(List.map ~f:Diagnostics_v1.to_diagnostic)
        ~downgrade_resp:(List.map ~f:Diagnostics_v1.of_diagnostic)
    ;;

    let v2 =
      Decl.Request.make_current_gen
        ~version:2
        ~req:Conv.unit
        ~resp:(Conv.list Diagnostic.sexp)
    ;;

    let decl =
      Decl.Request.make
        ~method_:(Method.Name.of_string "diagnostics")
        ~generations:[ v1; v2 ]
    ;;
  end

  module Shutdown = struct
    let v1 = Decl.Notification.make_current_gen ~conv:Conv.unit ~version:1

    let decl =
      Decl.Notification.make
        ~method_:(Method.Name.of_string "shutdown")
        ~generations:[ v1 ]
    ;;
  end

  module Format = struct
    let v1 =
      Decl.Request.make_gen
        ~req:Conv.unit
        ~resp:Conv.unit
        ~version:1
        ~upgrade_req:(fun () -> Path.dune_root)
        ~downgrade_req:(fun _ -> ())
        ~upgrade_resp:Fun.id
        ~downgrade_resp:Fun.id
    ;;

    let v2 = Decl.Request.make_current_gen ~req:Path.sexp ~resp:Conv.unit ~version:2

    let decl =
      Decl.Request.make ~method_:(Method.Name.of_string "format") ~generations:[ v1; v2 ]
    ;;
  end

  module Flush_file_watcher = struct
    type t =
      [ `Ok
      | `Not_in_watch_mode
      ]

    let sexp : (t, Conv.values) Conv.t =
      let open Conv in
      let ok = constr "ok" unit (fun () -> `Ok) in
      let not_in_watch_mode =
        constr "not_in_watch_mode" unit (fun () -> `Not_in_watch_mode)
      in
      sum
        [ econstr ok; econstr not_in_watch_mode ]
        (function
          | `Ok -> case () ok
          | `Not_in_watch_mode -> case () not_in_watch_mode)
    ;;

    let v1 = Decl.Request.make_current_gen ~req:Conv.unit ~resp:sexp ~version:1

    let decl =
      Decl.Request.make
        ~method_:(Method.Name.of_string "flush-file-watcher")
        ~generations:[ v1 ]
    ;;
  end

  module Format_dune_file = struct
    module V1 = struct
      let req =
        let open Conv in
        record
          (Record.make (fun path contents -> path, `Contents contents)
           |> Record.field "path" (required string) ~get:fst
           |> Record.field
                "contents"
                (required string)
                ~get:(fun (_, `Contents contents) -> contents)
           |> Record.finish)
      ;;
    end

    let v1 = Decl.Request.make_current_gen ~req:V1.req ~resp:Conv.string ~version:1

    let decl =
      Decl.Request.make
        ~method_:(Method.Name.of_string "format-dune-file")
        ~generations:[ v1 ]
    ;;
  end

  module Promote = struct
    let v1 = Decl.Request.make_current_gen ~req:Path.sexp ~resp:Conv.unit ~version:1

    let decl =
      Decl.Request.make ~method_:(Method.Name.of_string "promote") ~generations:[ v1 ]
    ;;
  end

  module Promote_many = struct
    let v1 =
      Decl.Request.make_gen
        ~req:Files_to_promote.sexp
        ~resp:Build_outcome_with_diagnostics.sexp
        ~version:1
        ~upgrade_req:(fun files -> { Promote_targets.files; matching = Exact })
        ~downgrade_req:(fun { Promote_targets.files; _ } -> files)
        ~upgrade_resp:Fun.id
        ~downgrade_resp:Fun.id
    ;;

    let v2 =
      Decl.Request.make_current_gen
        ~req:Promote_targets.sexp
        ~resp:Build_outcome_with_diagnostics.sexp
        ~version:2
    ;;

    let decl =
      Decl.Request.make
        ~method_:(Method.Name.of_string "promote_many")
        ~generations:[ v1; v2 ]
    ;;
  end

  module Build_dir = struct
    let v1 = Decl.Request.make_current_gen ~req:Conv.unit ~resp:Path.sexp ~version:1

    let decl =
      Decl.Request.make ~method_:(Method.Name.of_string "build_dir") ~generations:[ v1 ]
    ;;
  end

  module Runtest = struct
    let v1 =
      Decl.Request.make_current_gen
        ~req:Conv.(list string)
        ~resp:Build_outcome_with_diagnostics.sexp
        ~version:1
    ;;

    let decl =
      Decl.Request.make ~method_:(Method.Name.of_string "runtest") ~generations:[ v1 ]
    ;;
  end

  module Server_info = struct
    let v1 =
      Decl.Request.make_current_gen ~req:Conv.unit ~resp:Server_info.sexp ~version:1
    ;;

    let decl =
      Decl.Request.make ~method_:(Method.Name.of_string "server_info") ~generations:[ v1 ]
    ;;
  end

  module Get_concurrency = struct
    let v1 = Decl.Request.make_current_gen ~req:Conv.unit ~resp:Conv.int ~version:1

    let decl =
      Decl.Request.make
        ~method_:(Method.Name.of_string "get-concurrency")
        ~generations:[ v1 ]
    ;;
  end

  module Set_concurrency = struct
    let v1 = Decl.Request.make_current_gen ~req:Conv.int ~resp:Conv.int ~version:1

    let decl =
      Decl.Request.make
        ~method_:(Method.Name.of_string "set-concurrency")
        ~generations:[ v1 ]
    ;;
  end

  module Build = struct
    let v1 =
      Decl.Request.make_current_gen
        ~req:Conv.(list string)
        ~resp:Build_outcome_with_diagnostics.sexp_v1
        ~version:1
    ;;

    let v2 =
      Decl.Request.make_current_gen
        ~req:Conv.(list string)
        ~resp:Build_outcome_with_diagnostics.sexp_v2
        ~version:2
    ;;

    let decl =
      Decl.Request.make ~method_:(Method.Name.of_string "build") ~generations:[ v1; v2 ]
    ;;
  end

  module Action_plugin = struct
    module Build_deps = struct
      type t =
        { action_id : Action_id.t
        ; deps : Dep.Set.t
        }

      let conv =
        let open Conv in
        let to_ (action_id, deps) = { action_id; deps } in
        let from { action_id; deps } = action_id, deps in
        iso (pair Action_id.conv Dep.Set.conv) to_ from
      ;;
    end

    module Initialize_response = struct
      type t = { root : string }

      let conv =
        let open Conv in
        record
          (Record.make (fun root -> { root })
           |> Record.field "root" (required string) ~get:(fun { root } -> root)
           |> Record.finish)
      ;;
    end

    module Initialize = struct
      let v1 =
        Decl.Request.make_current_gen
          ~req:Action_id.conv
          ~resp:Initialize_response.conv
          ~version:1
      ;;

      let decl =
        Decl.Request.make
          ~method_:(Method.Name.of_string "dap/initialize")
          ~generations:[ v1 ]
      ;;
    end

    module Build_deps_request = struct
      let v1 =
        Decl.Request.make_current_gen
          ~req:Build_deps.conv
          ~resp:Conv.(option string)
          ~version:1
      ;;

      let decl =
        Decl.Request.make
          ~method_:(Method.Name.of_string "dap/build-deps")
          ~generations:[ v1 ]
      ;;
    end

    let initialize = Initialize.decl
    let build_deps = Build_deps_request.decl
  end

  let ping = Ping.decl
  let diagnostics = Diagnostics.decl
  let shutdown = Shutdown.decl
  let format = Format.decl
  let flush_file_watcher = Flush_file_watcher.decl
  let format_dune_file = Format_dune_file.decl
  let promote = Promote.decl
  let promote_many = Promote_many.decl
  let build_dir = Build_dir.decl
  let runtest = Runtest.decl
  let server_info = Server_info.decl
  let get_concurrency = Get_concurrency.decl
  let set_concurrency = Set_concurrency.decl
  let build = Build.decl
end

module Server_side = struct
  let notification name =
    let generation = Decl.Notification.make_current_gen ~conv:Message.sexp ~version:1 in
    Decl.Notification.make
      ~method_:(Method.Name.of_string ("notify/" ^ name))
      ~generations:[ generation ]
  ;;

  let abort = notification "abort"
  let log = notification "log"
end

module Poll = struct
  let cancel_gen = Decl.Notification.make_current_gen ~conv:Id.sexp ~version:1

  module Name = struct
    include String

    let make s = s
  end

  type 'a t =
    { poll : (Id.t, 'a option) Decl.request
    ; cancel : Id.t Decl.notification
    ; name : Name.t
    }

  let make name generations =
    let poll =
      Decl.Request.make ~method_:(Method.Name.of_string ("poll/" ^ name)) ~generations
    in
    let cancel =
      Decl.Notification.make
        ~method_:(Method.Name.of_string ("cancel-poll/" ^ name))
        ~generations:[ cancel_gen ]
    in
    { poll; cancel; name }
  ;;

  let poll t = t.poll
  let cancel t = t.cancel
  let name t = t.name

  module Progress = struct
    type 'counts legacy =
      | Waiting
      | In_progress of 'counts
      | Failed
      | Interrupted
      | Success

    let legacy_sexp fields =
      let open Conv in
      let waiting = constr "waiting" unit (fun () -> Waiting) in
      let failed = constr "failed" unit (fun () -> Failed) in
      let interrupted = constr "interrupted" unit (fun () -> Interrupted) in
      let success = constr "success" unit (fun () -> Success) in
      let in_progress =
        constr "in_progress" (record fields) (fun counts -> In_progress counts)
      in
      sum
        [ econstr waiting
        ; econstr failed
        ; econstr interrupted
        ; econstr success
        ; econstr in_progress
        ]
        (function
          | Waiting -> case () waiting
          | In_progress counts -> case counts in_progress
          | Failed -> case () failed
          | Interrupted -> case () interrupted
          | Success -> case () success)
    ;;

    let complete = Conv.(field "complete" (required int))
    let remaining = Conv.(field "remaining" (required int))

    let legacy_in_progress ~complete ~remaining ~failed : Progress.t =
      In_progress
        { complete
        ; remaining
        ; failed
        ; running_jobs = 0
        ; goals = 0
        ; run = None
        ; started_at = None
        ; action_duration = 0.
        }
    ;;

    module V1 = struct
      let sexp = legacy_sexp (Conv.both complete remaining)

      let to_progress : (int * int) legacy -> Progress.t = function
        | Waiting -> Waiting
        | In_progress (complete, remaining) ->
          legacy_in_progress ~complete ~remaining ~failed:0
        | Failed -> Failed
        | Interrupted -> Interrupted
        | Success -> Success
      ;;

      let of_progress : Progress.t -> (int * int) legacy = function
        | Waiting -> Waiting
        | In_progress { complete; remaining; _ } ->
          let counts = complete, remaining in
          In_progress counts
        | Failed -> Failed
        | Interrupted -> Interrupted
        | Success -> Success
      ;;
    end

    module V2 = struct
      let sexp =
        let open Conv in
        let failed = field "failed" (required int) in
        legacy_sexp (three complete remaining failed)
      ;;

      let to_progress : (int * int * int) legacy -> Progress.t = function
        | Waiting -> Waiting
        | In_progress (complete, remaining, failed) ->
          legacy_in_progress ~complete ~remaining ~failed
        | Failed -> Failed
        | Interrupted -> Interrupted
        | Success -> Success
      ;;

      let of_progress : Progress.t -> (int * int * int) legacy = function
        | Waiting -> Waiting
        | In_progress { complete; remaining; failed; _ } ->
          In_progress (complete, remaining, failed)
        | Failed -> Failed
        | Interrupted -> Interrupted
        | Success -> Success
      ;;
    end

    let name = "progress"

    let v1 =
      Decl.Request.make_gen
        ~version:1
        ~req:Id.sexp
        ~resp:(Conv.option V1.sexp)
        ~upgrade_req:Fun.id
        ~downgrade_req:Fun.id
        ~upgrade_resp:(Option.map ~f:V1.to_progress)
        ~downgrade_resp:(Option.map ~f:V1.of_progress)
    ;;

    let v2 =
      Decl.Request.make_gen
        ~version:2
        ~req:Id.sexp
        ~resp:(Conv.option V2.sexp)
        ~upgrade_req:Fun.id
        ~downgrade_req:Fun.id
        ~upgrade_resp:(Option.map ~f:V2.to_progress)
        ~downgrade_resp:(Option.map ~f:V2.of_progress)
    ;;

    let v3 =
      Decl.Request.make_current_gen
        ~version:3
        ~req:Id.sexp
        ~resp:(Conv.option Progress.sexp)
    ;;
  end

  module Diagnostic = struct
    let name = "diagnostic"

    let v1 =
      Decl.Request.make_gen
        ~version:1
        ~req:Id.sexp
        ~resp:(Conv.option (Conv.list Diagnostics_v1.Event.sexp))
        ~upgrade_req:Fun.id
        ~downgrade_req:Fun.id
        ~upgrade_resp:(Option.map ~f:(List.map ~f:Diagnostics_v1.Event.to_event))
        ~downgrade_resp:(Option.map ~f:(List.map ~f:Diagnostics_v1.Event.of_event))
    ;;

    let v2 =
      Decl.Request.make_current_gen
        ~version:2
        ~req:Id.sexp
        ~resp:(Conv.option (Conv.list Diagnostic.Event.sexp))
    ;;
  end

  module Job = struct
    module V1 = struct
      type job =
        { id : Job.Id.t
        ; pid : int
        ; description : unit Pp.t
        ; started_at : float
        }

      type event =
        | Start of job
        | Stop of Job.Id.t

      let job_sexp =
        let open Conv in
        record
          (Record.make (fun id pid description started_at ->
             { id; pid; description; started_at })
           |> Record.field "id" (required Job.Id.sexp) ~get:(fun { id; _ } -> id)
           |> Record.field "pid" (required int) ~get:(fun { pid; _ } -> pid)
           |> Record.field
                "description"
                (required sexp_pp_unit)
                ~get:(fun { description; _ } -> description)
           |> Record.field "started_at" (required float) ~get:(fun { started_at; _ } ->
             started_at)
           |> Record.finish)
      ;;

      let sexp =
        let open Conv in
        let start = constr "Start" job_sexp (fun a -> Start a) in
        let stop = constr "Stop" Job.Id.sexp (fun a -> Stop a) in
        sum
          [ econstr start; econstr stop ]
          (function
            | Start t -> case t start
            | Stop id -> case id stop)
      ;;

      let to_event : event -> Job.Event.t = function
        | Start { id; pid; description; started_at } ->
          Start
            { Job.id
            ; pid
            ; description
            ; started_at
            ; prog = None
            ; args = []
            ; dir = None
            ; targets = []
            ; job_slots = 1
            ; categories = []
            }
        | Stop id -> Stop { id; elapsed = None; exit_code = None }
      ;;

      let of_event : Job.Event.t -> event = function
        | Start { id; pid; description; started_at; _ } ->
          Start { id; pid; description; started_at }
        | Stop { id; _ } -> Stop id
      ;;
    end

    let name = "running-jobs"

    let v1 =
      Decl.Request.make_gen
        ~version:1
        ~req:Id.sexp
        ~resp:(Conv.option (Conv.list V1.sexp))
        ~upgrade_req:Fun.id
        ~downgrade_req:Fun.id
        ~upgrade_resp:(Option.map ~f:(List.map ~f:V1.to_event))
        ~downgrade_resp:(Option.map ~f:(List.map ~f:V1.of_event))
    ;;

    let v2 =
      Decl.Request.make_current_gen
        ~version:2
        ~req:Id.sexp
        ~resp:(Conv.option (Conv.list Job.Event.sexp))
    ;;
  end

  let progress =
    let open Progress in
    make name [ v1; v2; v3 ]
  ;;

  let diagnostic =
    let open Diagnostic in
    make name [ v1; v2 ]
  ;;

  let running_jobs =
    let open Job in
    make name [ v1; v2 ]
  ;;
end

module Builtin = struct
  type t =
    | Request :
        { decl : ('req, 'resp) Decl.Request.t
        ; declare_with_client : bool
        }
        -> t
    | Notification :
        { decl : 'payload Decl.Notification.t
        ; declare_with_client : bool
        }
        -> t

  let request ?(declare_with_client = true) decl = Request { decl; declare_with_client }

  let notification ?(declare_with_client = true) decl =
    Notification { decl; declare_with_client }
  ;;

  let all =
    [ request Public.ping
    ; request Public.diagnostics
    ; notification Public.shutdown
    ; request Public.format
    ; request Public.flush_file_watcher
    ; request Public.format_dune_file
    ; request Public.promote
    ; request Public.promote_many
    ; request Public.build_dir
    ; request Public.runtest
    ; request Public.server_info
    ; request Public.get_concurrency
    ; request Public.set_concurrency
    ; request Public.build
    ; request Public.Action_plugin.initialize
    ; request Public.Action_plugin.build_deps
    ; notification ~declare_with_client:false Server_side.abort
    ; notification ~declare_with_client:false Server_side.log
    ; request (Poll.poll Poll.running_jobs)
    ; request (Poll.poll Poll.diagnostic)
    ; request (Poll.poll Poll.progress)
    ; notification (Poll.cancel Poll.running_jobs)
    ; notification (Poll.cancel Poll.diagnostic)
    ; notification (Poll.cancel Poll.progress)
    ]
  ;;

  let declared_by_client =
    List.filter all ~f:(function
        | Request { declare_with_client; _ } | Notification { declare_with_client; _ } ->
        declare_with_client)
  ;;
end
