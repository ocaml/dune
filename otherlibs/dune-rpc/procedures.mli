open Import
open Types
open Exported_types

module Public : sig
  val ping : (unit, unit) Decl.Both.Request.t
  val diagnostics : (unit, Diagnostic.t list) Decl.Both.Request.t
  val shutdown : unit Decl.Both.Notification.t
  val format : (Path.t, Build_outcome_with_diagnostics.t) Decl.Both.Request.t
  val flush_file_watcher : (unit, [ `Ok | `Not_in_watch_mode ]) Decl.Both.Request.t
  val format_dune_file : (Path.t * [ `Contents of string ], string) Decl.Both.Request.t
  val promote : (Path.t, unit) Decl.Both.Request.t

  val promote_many
    : (Promote_targets.t, Build_outcome_with_diagnostics.t) Decl.Both.Request.t

  val pending_promotions : (unit, Pending_promotion.t list) Decl.Both.Request.t
  val build_dir : (unit, Path.t) Decl.Both.Request.t
  val runtest : (string list, Build_outcome_with_diagnostics.t) Decl.Both.Request.t
  val server_info : (unit, Server_info.t) Decl.Both.Request.t
  val get_concurrency : (unit, int) Decl.Both.Request.t
  val set_concurrency : (int, int) Decl.Both.Request.t
  val build : (string list, Build_outcome_with_diagnostics.t) Decl.Both.Request.t
  val cancel_request : Id.t Decl.Both.Notification.t
  val job_output : (Job_output.Request.t, Job_output.t option) Decl.Both.Request.t

  module Action_plugin : sig
    module Build_deps : sig
      type t =
        { action_id : Action_id.t
        ; deps : Dep.Set.t
        }

      val conv : t Conv.value
    end

    module Initialize_response : sig
      (** [root] is the absolute path of the action's sandbox-mapped build-context
          root. Dependency paths are relative to this root. *)
      type t = { root : string }

      val conv : t Conv.value
    end

    val initialize : (Action_id.t, Initialize_response.t) Decl.Both.Request.t
    val build_deps : (Build_deps.t, string option) Decl.Both.Request.t
  end
end

module Server_side : sig
  val abort_method : Method.Name.t
  val log_method : Method.Name.t
  val abort : Message.t Decl.Both.Notification.t
  val log : Message.t Decl.Both.Notification.t
end

module Poll : sig
  val progress : Progress.t Decl.Both.Poll.t
  val diagnostic : Diagnostic.Event.t list Decl.Both.Poll.t
  val running_jobs : Job.Event.t list Decl.Both.Poll.t
end

module Builtin : sig
  type t =
    | Request : ('req, 'resp) Decl.Both.Request.t -> t
    | Notification : 'payload Decl.Both.Notification.t -> t

  val all : t list
  val declared_by_client : t list
end
