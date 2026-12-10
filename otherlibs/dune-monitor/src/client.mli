type mode =
  | Tui
  | Plain of { quiet : bool }

type config =
  { mode : mode
  ; quit_on_disconnect : bool
  ; root : string option
  ; build_dir : string option
  ; trace_file : string option
  }

val find_workspace_root : string -> string
val relativize_to_cwd : string -> string
val resolve_root_and_build_dir : config -> string * string

val resolve_actual_build_dir
  :  where:Dune_rpc.Private.Where.t
  -> workspace_root:string
  -> fallback:string
  -> string option
  -> string

val run_session
  :  state:Monitor_state.t
  -> plain:Plain.t option
  -> quit:unit Lwt.t
  -> config:config
  -> where:Dune_rpc.Private.Where.t
  -> workspace_root:string
  -> default_build_dir:string
  -> Lwt_io.input_channel * Lwt_io.output_channel
  -> [ `Disconnected | `Version_error of string ] Lwt.t

val rpc_loop
  :  state:Monitor_state.t
  -> plain:Plain.t option
  -> quit:unit Lwt.t
  -> on_quit:(unit -> unit)
  -> config:config
  -> retry_delay:float
  -> (int * string option) Lwt.t

val run : config -> int Lwt.t
