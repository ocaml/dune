open Import
open Types
open Exported_types

module Public = struct
  let request_v1 method_ ~req ~resp =
    Decl.Spec.Request.create
      ~method_:(Method.Name.of_string method_)
      ~version:1
      ~req
      ~resp
    |> Decl.Both.Request.singleton
  ;;

  let notification_v1 method_ ~payload =
    Decl.Spec.Notification.create
      ~method_:(Method.Name.of_string method_)
      ~version:1
      ~payload
    |> Decl.Both.Notification.singleton
  ;;

  let ping = request_v1 "ping" ~req:Conv.unit ~resp:Conv.unit

  let diagnostics =
    let method_ = Method.Name.of_string "diagnostics" in
    let v1 =
      Decl.Spec.Request.create
        ~method_
        ~version:1
        ~req:Conv.unit
        ~resp:(Conv.list Diagnostics_v1.sexp)
    in
    let v2 =
      Decl.Spec.Request.create
        ~method_
        ~version:2
        ~req:Conv.unit
        ~resp:(Conv.list Diagnostic.sexp)
    in
    Decl.Both.Request.singleton v1
    |> Decl.Both.Request.map_resp
         ~upgrade:(List.map ~f:Diagnostics_v1.to_diagnostic)
         ~downgrade:(List.map ~f:Diagnostics_v1.of_diagnostic)
    |> Decl.Both.Request.add v2
  ;;

  let shutdown = notification_v1 "shutdown" ~payload:Conv.unit

  let format =
    let method_ = Method.Name.of_string "format" in
    let v1 =
      Decl.Spec.Request.create ~method_ ~version:1 ~req:Conv.unit ~resp:Conv.unit
    in
    let v2 =
      Decl.Spec.Request.create ~method_ ~version:2 ~req:Path.sexp ~resp:Conv.unit
    in
    let v3 =
      Decl.Spec.Request.create
        ~method_
        ~version:3
        ~req:Path.sexp
        ~resp:Build_outcome_with_diagnostics.sexp
    in
    Decl.Both.Request.singleton v1
    |> Decl.Both.Request.map_req
         ~upgrade:(fun () -> Path.dune_root)
         ~downgrade:(fun _ -> ())
    |> Decl.Both.Request.add v2
    |> Decl.Both.Request.map_resp
         ~upgrade:(fun () -> Build_outcome_with_diagnostics.Success)
         ~downgrade:(fun _ -> ())
    |> Decl.Both.Request.add v3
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
    let method_ = Method.Name.of_string "promote_many" in
    let v1 =
      Decl.Spec.Request.create
        ~method_
        ~version:1
        ~req:Files_to_promote.sexp_v1
        ~resp:Build_outcome_with_diagnostics.sexp
    in
    let v2 =
      Decl.Spec.Request.create
        ~method_
        ~version:2
        ~req:Promote_targets.sexp_v2
        ~resp:Build_outcome_with_diagnostics.sexp
    in
    let v3 =
      Decl.Spec.Request.create
        ~method_
        ~version:3
        ~req:Promote_targets.sexp_v3
        ~resp:Build_outcome_with_diagnostics.sexp
    in
    Decl.Both.Request.singleton v1
    |> Decl.Both.Request.map_req
         ~upgrade:(fun files -> { Promote_targets.files; matching = Exact })
         ~downgrade:(fun { Promote_targets.files; _ } -> files)
    |> Decl.Both.Request.add v2
    |> Decl.Both.Request.add v3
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
    let method_ = Method.Name.of_string "build" in
    let v1 =
      Decl.Spec.Request.create
        ~method_
        ~version:1
        ~req:Conv.(list string)
        ~resp:Build_outcome_with_diagnostics.sexp_v1
    in
    let v2 =
      Decl.Spec.Request.create
        ~method_
        ~version:2
        ~req:Conv.(list string)
        ~resp:Build_outcome_with_diagnostics.sexp_v2
    in
    Decl.Both.Request.singleton v1 |> Decl.Both.Request.add v2
  ;;

  let cancel_request = notification_v1 "cancel-request" ~payload:Id.sexp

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
  let log_method = Method.Name.of_string "notify/log"

  let notification method_ =
    Decl.Spec.Notification.create ~method_ ~version:1 ~payload:Message.sexp
    |> Decl.Both.Notification.singleton
  ;;

  let abort = notification abort_method
  let log = notification log_method
end

module Poll = struct
  let progress =
    Decl.Both.Poll.singleton ~name:"progress" ~version:1 ~resp:Progress.sexp_v1
    |> Decl.Both.Poll.add ~name:"progress" ~version:2 ~resp:Progress.sexp_v2
    |> Decl.Both.Poll.add ~name:"progress" ~version:3 ~resp:Progress.sexp
  ;;

  let diagnostic =
    Decl.Both.Poll.singleton
      ~name:"diagnostic"
      ~version:1
      ~resp:(Conv.list Diagnostics_v1.Event.sexp)
    |> Decl.Both.Poll.map_resp
         ~upgrade:(List.map ~f:Diagnostics_v1.Event.to_event)
         ~downgrade:(List.map ~f:Diagnostics_v1.Event.of_event)
    |> Decl.Both.Poll.add
         ~name:"diagnostic"
         ~version:2
         ~resp:(Conv.list Diagnostic.Event.sexp)
  ;;

  let running_jobs =
    Decl.Both.Poll.singleton
      ~name:"running-jobs"
      ~version:1
      ~resp:(Conv.list Job.Event.sexp)
  ;;
end

module Builtin = struct
  type t =
    | Request : ('req, 'resp) Decl.Both.Request.t -> t
    | Notification : 'payload Decl.Both.Notification.t -> t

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
    [ Request (Decl.Both.Poll.poll Poll.running_jobs)
    ; Request (Decl.Both.Poll.poll Poll.diagnostic)
    ; Request (Decl.Both.Poll.poll Poll.progress)
    ; Notification (Decl.Both.Poll.cancel Poll.running_jobs)
    ; Notification (Decl.Both.Poll.cancel Poll.diagnostic)
    ; Notification (Decl.Both.Poll.cancel Poll.progress)
    ]
  ;;

  let all = client_public @ server_side @ client_polls
  let declared_by_client = client_public @ client_polls
end
