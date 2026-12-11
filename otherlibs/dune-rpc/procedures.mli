open Import
open Types
open Exported_types

module Public : sig
  val ping : (unit, unit) Decl.Request.t
  val diagnostics : (unit, Diagnostic.t list) Decl.Request.t
  val shutdown : unit Decl.Notification.t
  val format : (Path.t, Build_outcome_with_diagnostics.t) Decl.Request.t
  val flush_file_watcher : (unit, [ `Ok | `Not_in_watch_mode ]) Decl.Request.t
  val format_dune_file : (Path.t * [ `Contents of string ], string) Decl.Request.t
  val promote : (Path.t, unit) Decl.Request.t
  val promote_many : (Promote_targets.t, Build_outcome_with_diagnostics.t) Decl.Request.t
  val pending_promotions : (unit, Pending_promotion.t list) Decl.Request.t
  val build_dir : (unit, Path.t) Decl.Request.t
  val runtest : (string list, Build_outcome_with_diagnostics.t) Decl.Request.t
  val server_info : (unit, Server_info.t) Decl.Request.t
  val get_concurrency : (unit, int) Decl.Request.t
  val set_concurrency : (int, int) Decl.Request.t
  val build : (string list, Build_outcome_with_diagnostics.t) Decl.Request.t
  val cancel_request : Id.t Decl.Notification.t
  val job_output : (Job_output.Request.t, Job_output.t option) Decl.Request.t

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

    val initialize : (Action_id.t, Initialize_response.t) Decl.Request.t
    val build_deps : (Build_deps.t, string option) Decl.Request.t
  end
end

module Server_side : sig
  val abort : Message.t Decl.Notification.t
  val log : Message.t Decl.Notification.t
end

module Poll : sig
  type 'a t

  val poll : 'a t -> (Id.t, 'a option) Decl.Request.t
  val cancel : 'a t -> Id.t Decl.Notification.t

  module Name : sig
    type t

    val make : string -> t
    val compare : t -> t -> Ordering.t
  end

  val make : Name.t -> (Id.t, 'a option) Decl.Request.gen list -> 'a t
  val name : 'a t -> Name.t
  val progress : Progress.t t
  val diagnostic : Diagnostic.Event.t list t
  val running_jobs : Job.Event.t list t
end

module Builtin : sig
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

  val all : t list
  val declared_by_client : t list
end
