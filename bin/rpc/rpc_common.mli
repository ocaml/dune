open Import

(** The current active RPC server, raising an exception if no RPC server is
    currently running. *)
val active_server_exn : unit -> Dune_rpc.Where.t

(** Raise an RPC response error. *)
val raise_rpc_error : Dune_rpc.Response.Error.t -> 'a

(** Cmdliner term for a generic RPC client. *)
val client_term : Common.Builder.t -> (unit -> 'a Fiber.t) -> 'a

(** Cmdliner argument for a wait flag. *)
val wait_term : bool Cmdliner.Term.t

(** Encode the targets as [Dune_lang.t], and then as strings suitable to
    be sent via RPC. *)
val prepare_targets : Dune_lang.Dep_conf.t list -> string list

(** Rebase relative target paths from the client's directory to its workspace
    root. *)
val prepare_targets_relative_to_root
  :  Workspace_root.t
  -> Dune_lang.Dep_conf.t list
  -> string list

(** Send a request to the RPC server. If [wait], it will poll forever until a server is listening.
    Should be scheduled by a scheduler that does not come with a RPC server on its own.

    [warn_forwarding] defaults to false; when true, warns the user that since a RPC server is running, some arguments are ignored.
    [lock_held_by] defaults to [Unknown], is only used to allow error messages to print the PID. *)
val fire_request
  :  name:string
  -> wait:bool
  -> ?warn_forwarding:bool
  -> ?lock_held_by:Global_lock.Lock_held_by.t
  -> Common.Builder.t
  -> ('a, 'b) Dune_rpc.Decl.request
  -> 'a
  -> 'b Fiber.t

(** Like [fire_request], but returns [None] if no RPC server is reachable or if
    the server does not support [request]. *)
val try_fire_request
  :  name:string
  -> ?warn_forwarding:bool
  -> ?lock_held_by:Global_lock.Lock_held_by.t
  -> Common.Builder.t
  -> ('a, 'b) Dune_rpc.Decl.request
  -> 'a
  -> 'b option Fiber.t

(** Like [fire_request], but also subscribe to and display the progress in the
    status line if [config] enables it. *)
val fire_request_with_progress
  :  name:string
  -> wait:bool
  -> ?warn_forwarding:bool
  -> ?lock_held_by:Global_lock.Lock_held_by.t
  -> config:Dune_config.t
  -> Common.Builder.t
  -> ('a, 'b) Dune_rpc.Decl.request
  -> 'a
  -> 'b Fiber.t

(** Send a notification to the RPC server. If [wait], it will poll forever until a server is listening.
    Should be scheduled by a scheduler that does not come with a RPC server on its own.

    [warn_forwarding] defaults to false; when true, warns the user that since a RPC server is running, some arguments are ignored.
    [lock_held_by] defaults to [Unknown], is only used to allow error messages to print the PID. *)
val fire_notification
  :  name:string
  -> wait:bool
  -> ?warn_forwarding:bool
  -> ?lock_held_by:Global_lock.Lock_held_by.t
  -> Common.Builder.t
  -> 'a Dune_rpc.Decl.notification
  -> 'a
  -> unit Fiber.t

val wrap_build_outcome_exn
  :  print_on_success:bool
  -> Dune_rpc.Build_outcome_with_diagnostics.t
  -> unit

(** Build files using the running server. *)
val build_files
  :  ?warn_forwarding:bool
  -> config:Dune_config.t
  -> lock_held_by:Global_lock.Lock_held_by.t
  -> Common.Builder.t
  -> Path.t list
  -> unit Fiber.t

(** Warn the user that since a RPC server is running, some arguments are ignored. *)
val warn_ignore_arguments : Global_lock.Lock_held_by.t -> unit
