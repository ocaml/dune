val split_eq_options : string array -> string array

val resolve_mode
  :  plain:bool
  -> display:string option
  -> interactive:bool
  -> (Client.mode, string) result
