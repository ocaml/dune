open Import

val max_bytes : int
val base64_encode : string -> string
val osc52_sequence : tmux:bool -> string -> string
val format_loc : Lexbuf.Loc.t -> string option
val write_osc52 : Unix.file_descr -> tmux:bool -> string -> unit Lwt.t
