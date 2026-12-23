(** Implementation of versioned files *)

module First_line = Versioned_file_first_line

module type S = Versioned_file_intf.S

module Make (Data : sig
    type t
  end) : S with type data := Data.t

val load_exn : Syntax.t -> Path.t -> f:(Syntax.Version.t -> 'a Decoder.t) -> 'a
val load : Syntax.t -> Path.t -> f:(Syntax.Version.t -> 'a Decoder.t) -> 'a Or_exn.t

val parse_contents
  :  Syntax.t
  -> Lexing.lexbuf
  -> f:(Syntax.Version.t -> 'a Decoder.t)
  -> 'a

(** Raise with an informative message when seeing a (lang ...) field. *)
val no_more_lang : unit Decoder.fields_parser
