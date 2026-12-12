val make_diag : int -> string -> Dune_rpc.Private.Diagnostic.t
val make_job : int -> int -> string -> Dune_rpc.Private.Job.t
val make_loc : string -> int -> Stdune.Lexbuf.Loc.t
val sample_server_info : Dune_rpc.Private.Server_info.t

module In_progress : sig
  type t =
    { complete : int
    ; remaining : int
    ; failed : int
    ; running_jobs : int
    ; goals : int
    ; run : int option
    ; started_at : float option
    ; action_duration : float
    }

  val default : t
  val to_progress : t -> Dune_rpc.Private.Progress.t
end

val sample_lwd : 'a Lwd.t -> 'a
val stabilize_ui : Nottui.Renderer.t -> int * int -> Nottui.Ui.t Lwd.root -> Notty.I.t
val render_plain_rows : size:int * int -> Notty.I.t -> string list
val print_image : size:int * int -> Notty.I.t -> unit
val atom : string -> Csexp.t
val list : Csexp.t list -> Csexp.t
val kv : string -> string -> Csexp.t
val kv_list : string -> Csexp.t list -> Csexp.t
val trace_sexp : string -> string -> ts:int -> Csexp.t list -> Csexp.t
val trace_dur_sexp : string -> string -> ts:int -> dur_ns:int64 -> Csexp.t list -> Csexp.t
val build_start_sexp : ts:int -> run_id:int -> Csexp.t list -> Csexp.t
val build_finish_sexp : ts:int -> dur_ns:int64 -> run_id:int -> Csexp.t list -> Csexp.t
val parse_trace_event : Csexp.t -> Dune_monitor.Trace_event.t
val cache_event : ts:int -> string -> string -> Dune_monitor.Trace_event.t
val promote_event : ts:int -> how:string option -> string -> Dune_monitor.Trace_event.t
val with_timeout : float -> string -> 'a Lwt.t -> 'a Lwt.t
val wait_or_timeout : float -> 'a Lwt.t -> 'a option Lwt.t
val with_temp_dir : prefix:string -> (string -> 'a) -> 'a
