val split_eq_options : string array -> string array

val resolve_mode
  :  plain:bool
  -> display:string option
  -> is_tty:bool
  -> inside_emacs:bool
  -> (Client.mode, string) result
