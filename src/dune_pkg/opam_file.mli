(** Parsing and interpretation of opam files *)

open Import

(** [opam_file_of_string_exn ~contents p] creates an [Opam_manifest.t] from
    [content] and stores [p] as the location of the OPAM file. *)
val opam_file_of_string_exn : contents:string -> Path.t -> Opam_manifest.t

(** [opam_file_of_path p] reads the file at path [p] and creates an
    [Opam_manifest.t] from the contents *)
val opam_file_of_path : Path.t -> Opam_manifest.t

val opam_file_with
  :  package:Opam_package.t
  -> url:Opam_url.t option
  -> Opam_manifest.t
  -> Opam_manifest.t

type value := Opam_syntax.value

(** Type of opam files *)
type t = Opam_syntax.opamfile

(** Parse the contents of an opam file *)
val parse : filename:string -> string -> t

(** Parse just a value *)
val parse_value : filename:string -> string -> value

val existing_variables : t -> String.Set.t

module Create : sig
  val string : string -> value
  val list : ('a -> value) -> 'a list -> value
  val string_list : string list -> value
  val normalise_field_order : (string * value) list -> (string * value) list
  val of_bindings : (string * value) list -> file:Path.t -> t
end

(** Construct a package description from an opam file and its contents *)
val load_opam_file_with_contents
  :  contents:string
  -> Path.Source.t
  -> Package_name.t
  -> Dune_lang.Package.t
