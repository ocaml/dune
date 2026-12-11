open Import

type target =
  { file : Path.External.t
  ; line : int option
  }

type command =
  { prog : string
  ; args : string list
  }

val resolve_editor : env:(string -> string option) -> string option
val target_of_loc : workspace_root:Path.External.t -> Lexbuf.Loc.t -> target option
val build_command : editor:string -> target -> command option

val command_for_loc
  :  env:(string -> string option)
  -> workspace_root:Path.External.t
  -> Lexbuf.Loc.t
  -> (command, string) result

val run : command -> (unit, string) result Lwt.t
