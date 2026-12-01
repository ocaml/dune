(** Environments in which package dependencies are solved. *)

open Import

(** Map of solver variables. *)
module Variables : sig
  type t

  val empty : t
  val equal : t -> t -> bool
  val hash : t -> int
  val repr : t Repr.t
  val compare : t -> t -> ordering
  val to_dyn : t -> Dyn.t
  val is_empty : t -> bool

  (** [is_subset t ~of_] is true iff each binding in [t] is also present in
      [of_] *)
  val is_subset : t -> of_:t -> bool

  val encode : t Encoder.t
  val decode : t Decoder.t
  val set : t -> Package_variable_name.t -> Variable_value.t -> t
  val get : t -> Package_variable_name.t -> Variable_value.t option
  val mem : t -> Package_variable_name.t -> bool

  (** [extend a b] is [a] overwritten with the content of [b]. *)
  val extend : t -> t -> t

  val pp : t -> 'a Pp.t
  val pp_oneline : t -> 'a Pp.t
  val unset_multi : t -> Package_variable_name.Set.t -> t

  (** [remove_all_except t names] is [t] with only the bindings whose names
      appear in [names]. *)
  val remove_all_except : t -> Package_variable_name.Set.t -> t

  (** [remove_all_except_platform_specific t] is [t] with only the bindings that
      are platform-specific. *)
  val remove_all_except_platform_specific : t -> t

  (** A list of environments comprising the most common platforms. Dune will
      solve dependencies for these platforms unless alternative platforms are
      specified in dune-workspace. *)
  val popular_platform_envs : t list

  (** [to_env t] is the opam filter environment binding the global variables
      of [t], and nothing else. *)
  val to_env : t -> OpamFilter.env

  (** Assign each unset platform variable in [t] to a sentinel value. For a
      description of how sentinel values are chosen and why they are necessary,
      see the documentation of [Variable_value.sentinel_value_of_variable_name]. *)
  val add_sentinel_values_for_unset_platform_vars : t -> t

  module Map : Map.S with type key = t
  module Set : Set.S with type elt = t and type 'a map = 'a Map.t
end

(** An environment in which package dependencies are solved. *)
type t

val make : Variables.t -> t
val equal : t -> t -> bool
val hash : t -> int
val compare : t -> t -> ordering
val to_dyn : t -> Dyn.t
val variables : t -> Variables.t
val pp : t -> 'a Pp.t

(** [get t name] is [Variables.get (variables t) name]. *)
val get : t -> Package_variable_name.t -> Variable_value.t option

(** [extend t variables] is [t] with its variables overwritten with
    [variables]. *)
val extend : t -> Variables.t -> t

val unset_multi : t -> Package_variable_name.Set.t -> t

(** [add_sentinel_values_for_unset_platform_vars t] is [t] with
    [Variables.add_sentinel_values_for_unset_platform_vars] applied to its
    variables. *)
val add_sentinel_values_for_unset_platform_vars : t -> t

(** [combine ~current_system ~context ~unset] is the combination of the default
    variables, [current_system] and [context] in increasing priority order and
    with variables in [unset] removed.

    The default variables are:
    - ["opam-version"], set to the version of opam vendored in Dune;
    - ["with-doc"], set to ["false"];
    - ["with-dev-setup"], set to ["false"];
    - ["post"], set to ["true"]. *)
val combine
  :  current_system:Variables.t option
  -> context:Variables.t option
  -> unset:Package_variable_name.Set.t option
  -> t

(** [to_env t] is [Variables.to_env (variables t)]. *)
val to_env : t -> OpamFilter.env

module Map : Map.S with type key = t
