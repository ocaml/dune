type alias =
  | Alias of string
  | Alias_rec of string

(** Recognize CLI alias shorthand, leaving the suffix literal. *)
val parse_alias : string -> alias option
