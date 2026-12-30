open Import

(** Setup format alias actions for the given dir. If tools like ocamlformat are
    not available in $PATH, just display an error message when the alias is
    built. *)
val setup_alias : Super_context.t -> dir:Path.Build.t -> unit Memo.t

(** [uses_ocamlformat dir] is whether the format alias of [dir] or of one of its
    subdirectories formats a file with ocamlformat in a context with dev tools
    enabled. *)
val uses_ocamlformat : Path.Source.t -> bool Memo.t
