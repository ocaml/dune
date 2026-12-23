open Import
open Types
open Exported_types

module Public = struct
  let request_v1 method_ ~req ~resp =
    Decl.Request.make
      ~method_:(Method.Name.of_string method_)
      ~generations:[ Decl.Request.make_current_gen ~req ~resp ~version:1 ]
  ;;

  let ping = request_v1 "ping" ~req:Conv.unit ~resp:Conv.unit

  let diagnostics =
    let v1 =
      Decl.Request.make_gen
        ~version:1
        ~req:Conv.unit
        ~resp:(Conv.list Diagnostics_v1.sexp)
        ~upgrade_req:Fun.id
        ~downgrade_req:Fun.id
        ~upgrade_resp:(List.map ~f:Diagnostics_v1.to_diagnostic)
        ~downgrade_resp:(List.map ~f:Diagnostics_v1.of_diagnostic)
    in
    let v2 =
      Decl.Request.make_current_gen
        ~version:2
        ~req:Conv.unit
        ~resp:(Conv.list Diagnostic.sexp)
    in
    Decl.Request.make
      ~method_:(Method.Name.of_string "diagnostics")
      ~generations:[ v1; v2 ]
  ;;

  let shutdown =
    Decl.Notification.make
      ~method_:(Method.Name.of_string "shutdown")
      ~generations:[ Decl.Notification.make_current_gen ~conv:Conv.unit ~version:1 ]
  ;;

  let format =
    let upgrade_resp () = Build_outcome_with_diagnostics.Success in
    let downgrade_resp _ = () in
    let v1 =
      Decl.Request.make_gen
        ~req:Conv.unit
        ~resp:Conv.unit
        ~version:1
        ~upgrade_req:(fun () -> Path.dune_root)
        ~downgrade_req:(fun _ -> ())
        ~upgrade_resp
        ~downgrade_resp
    in
    let v2 =
      Decl.Request.make_gen
        ~req:Path.sexp
        ~resp:Conv.unit
        ~version:2
        ~upgrade_req:Fun.id
        ~downgrade_req:Fun.id
        ~upgrade_resp
        ~downgrade_resp
    in
    let v3 =
      Decl.Request.make_current_gen
        ~req:Path.sexp
        ~resp:Build_outcome_with_diagnostics.sexp
        ~version:3
    in
    Decl.Request.make
      ~method_:(Method.Name.of_string "format")
      ~generations:[ v1; v2; v3 ]
  ;;

  let flush_file_watcher =
    let resp =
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
    in
    request_v1 "flush-file-watcher" ~req:Conv.unit ~resp
  ;;

  let format_dune_file =
    let req =
      let open Conv in
      record
        (Record.make (fun path contents -> path, `Contents contents)
         |> Record.field "path" (required string) ~get:fst
         |> Record.field "contents" (required string) ~get:(fun (_, `Contents contents) ->
           contents)
         |> Record.finish)
    in
    request_v1 "format-dune-file" ~req ~resp:Conv.string
  ;;

  let promote = request_v1 "promote" ~req:Path.sexp ~resp:Conv.unit

  let promote_many =
    let v1 =
      Decl.Request.make_gen
        ~req:Files_to_promote.sexp_v1
        ~resp:Build_outcome_with_diagnostics.sexp
        ~version:1
        ~upgrade_req:(fun files -> { Promote_targets.files; matching = Exact })
        ~downgrade_req:(fun { Promote_targets.files; _ } -> files)
        ~upgrade_resp:Fun.id
        ~downgrade_resp:Fun.id
    in
    let v2 =
      Decl.Request.make_current_gen
        ~req:Promote_targets.sexp_v2
        ~resp:Build_outcome_with_diagnostics.sexp
        ~version:2
    in
    let v3 =
      Decl.Request.make_current_gen
        ~req:Promote_targets.sexp_v3
        ~resp:Build_outcome_with_diagnostics.sexp
        ~version:3
    in
    Decl.Request.make
      ~method_:(Method.Name.of_string "promote_many")
      ~generations:[ v1; v2; v3 ]
  ;;

  let pending_promotions =
    request_v1
      "pending_promotions"
      ~req:Conv.unit
      ~resp:(Conv.list Pending_promotion.sexp)
  ;;

  let build_dir = request_v1 "build_dir" ~req:Conv.unit ~resp:Path.sexp

  let runtest =
    request_v1 "runtest" ~req:Conv.(list string) ~resp:Build_outcome_with_diagnostics.sexp
  ;;

  let server_info = request_v1 "server_info" ~req:Conv.unit ~resp:Server_info.sexp
  let get_concurrency = request_v1 "get-concurrency" ~req:Conv.unit ~resp:Conv.int
  let set_concurrency = request_v1 "set-concurrency" ~req:Conv.int ~resp:Conv.int

  let build =
    let v1 =
      Decl.Request.make_current_gen
        ~req:Conv.(list string)
        ~resp:Build_outcome_with_diagnostics.sexp_v1
        ~version:1
    in
    let v2 =
      Decl.Request.make_current_gen
        ~req:Conv.(list string)
        ~resp:Build_outcome_with_diagnostics.sexp_v2
        ~version:2
    in
    Decl.Request.make ~method_:(Method.Name.of_string "build") ~generations:[ v1; v2 ]
  ;;

  let cancel_request =
    Decl.Notification.make
      ~method_:(Method.Name.of_string "cancel-request")
      ~generations:[ Decl.Notification.make_current_gen ~conv:Id.sexp ~version:1 ]
  ;;

  let job_output =
    request_v1
      "job_output"
      ~req:Job_output.Request.sexp
      ~resp:(Conv.option Job_output.sexp)
  ;;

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

    let initialize =
      request_v1 "dap/initialize" ~req:Action_id.conv ~resp:Initialize_response.conv
    ;;

    let build_deps =
      request_v1 "dap/build-deps" ~req:Build_deps.conv ~resp:Conv.(option string)
    ;;
  end
end

module Server_side = struct
  let abort_method = Method.Name.of_string "notify/abort"

  let notification method_ =
    let generation = Decl.Notification.make_current_gen ~conv:Message.sexp ~version:1 in
    Decl.Notification.make ~method_ ~generations:[ generation ]
  ;;

  let abort = notification abort_method
  let log = notification (Method.Name.of_string "notify/log")
end

module Poll = struct
  let cancel_gen = Decl.Notification.make_current_gen ~conv:Id.sexp ~version:1

  module Name = struct
    type t = string

    let make s = s
  end

  type 'a t =
    { poll : (Id.t, 'a option) Decl.request
    ; cancel : Id.t Decl.notification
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
    { poll; cancel }
  ;;

  let poll { poll; _ } = poll
  let cancel { cancel; _ } = cancel

  module Progress = struct
    let name = "progress"

    let v1 =
      Decl.Request.make_current_gen
        ~version:1
        ~req:Id.sexp
        ~resp:(Conv.option Progress.sexp_v1)
    ;;

    let v2 =
      Decl.Request.make_current_gen
        ~version:2
        ~req:Id.sexp
        ~resp:(Conv.option Progress.sexp_v2)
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
    let name = "running-jobs"

    let v1 =
      Decl.Request.make_current_gen
        ~req:Id.sexp
        ~resp:(Conv.option (Conv.list Job.Event.sexp))
        ~version:1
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
    make name [ v1 ]
  ;;
end

module Builtin = struct
  type t =
    | Request : ('req, 'resp) Decl.Request.t -> t
    | Notification : 'payload Decl.Notification.t -> t

  let client_public =
    [ Request Public.ping
    ; Request Public.diagnostics
    ; Notification Public.shutdown
    ; Request Public.format
    ; Request Public.flush_file_watcher
    ; Request Public.format_dune_file
    ; Request Public.promote
    ; Request Public.promote_many
    ; Request Public.pending_promotions
    ; Request Public.build_dir
    ; Request Public.runtest
    ; Request Public.server_info
    ; Request Public.get_concurrency
    ; Request Public.set_concurrency
    ; Request Public.build
    ; Notification Public.cancel_request
    ; Request Public.job_output
    ; Request Public.Action_plugin.initialize
    ; Request Public.Action_plugin.build_deps
    ]
  ;;

  let server_side = [ Notification Server_side.abort; Notification Server_side.log ]

  let client_polls =
    [ Request (Poll.poll Poll.running_jobs)
    ; Request (Poll.poll Poll.diagnostic)
    ; Request (Poll.poll Poll.progress)
    ; Notification (Poll.cancel Poll.running_jobs)
    ; Notification (Poll.cancel Poll.diagnostic)
    ; Notification (Poll.cancel Poll.progress)
    ]
  ;;

  let all = client_public @ server_side @ client_polls
  let declared_by_client = client_public @ client_polls
end
