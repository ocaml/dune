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

val run : config -> int Lwt.t
