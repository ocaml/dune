open Import

type mode =
  | Tui
  | Plain

type config =
  { mode : mode
  ; ascii : bool
  ; quit_on_disconnect : bool
  ; root : string option
  ; build_dir : string option
  ; trace_file : string option
  }

type resolved_paths =
  { workspace_root : Path.External.t
  ; build_dir : Path.External.t
  }

val find_workspace_root : Path.External.t -> Path.External.t
val relativize_to_cwd : Path.External.t -> string
val resolve_root_and_build_dir : config -> resolved_paths

val resolve_actual_build_dir
  :  where:Dune_rpc.Private.Where.t
  -> workspace_root:Path.External.t
  -> fallback:Path.External.t
  -> string option
  -> Path.External.t

type ping_config =
  { interval : Time.Span.t
  ; timeout : Time.Span.t
  }

val run_session
  :  state:Monitor_state.t
  -> plain:Plain.t option
  -> quit:unit Lwt.t
  -> config:config
  -> ping:ping_config option
  -> where:Dune_rpc.Private.Where.t
  -> workspace_root:Path.External.t
  -> default_build_dir:Path.External.t
  -> Lwt_io.input_channel * Lwt_io.output_channel
  -> [ `Disconnected | `Version_error of string ] Lwt.t

val rpc_loop
  :  state:Monitor_state.t
  -> plain:Plain.t option
  -> quit:unit Lwt.t
  -> on_quit:(unit -> unit)
  -> config:config
  -> retry_delay:Time.Span.t
  -> (unit, string) result Lwt.t

val run : config -> int Lwt.t
