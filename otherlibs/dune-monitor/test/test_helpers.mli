val make_diag : int -> string -> Dune_rpc.Private.Diagnostic.t
val make_job : int -> int -> string -> Dune_rpc.Private.Job.t
val stabilize_ui : Nottui.Renderer.t -> int * int -> Nottui.Ui.t Lwd.root -> Notty.I.t
val render_plain_rows : size:int * int -> Notty.I.t -> string list
val print_image : size:int * int -> Notty.I.t -> unit
val atom : string -> Csexp.t
val list : Csexp.t list -> Csexp.t
val parse_trace_event : Csexp.t -> Dune_monitor.Trace_event.t
