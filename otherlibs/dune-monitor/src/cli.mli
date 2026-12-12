type parsed =
  { quit_on_disconnect : bool
  ; plain : bool
  ; ascii : bool
  ; list_instances : bool
  ; root : string option
  ; build_dir : string option
  ; trace_file : string option
  }

val split_eq_options : string array -> string array
val parse_argv : string array -> (parsed, [ `Help of string | `Bad of string ]) result
val resolve_mode : plain:bool -> is_tty:bool -> inside_emacs:bool -> Client.mode
