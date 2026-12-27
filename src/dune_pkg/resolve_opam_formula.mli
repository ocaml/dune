open Import

(** Evaluate the filters in a filtered formula returning the resulting formula.
    The environment must bind "with-test", "with-doc" and "with-dev-setup". *)
val apply_filter
  :  Opam_filter.env
  -> formula:Opam_filter.filtered_formula
  -> Opam_formula.t

module Version_constraint : sig
  type t = Dune_lang.Relop.t * Package_version.t
end

module Unsatisfied_formula_hint : sig
  type t =
    | Missing_package of Package_name.t
    | Unsatisfied_version_constraint of
        { package_name : Package_name.t
        ; found_version : Package_version.t
        ; version_constraint : Version_constraint.t
        }

  val to_dyn : t -> Dyn.t
  val pp : t -> 'a Pp.t
end

(** An unsatisfied formula is accompanied by a list of hints rather than a
    single hint as a formula may be unsatisfied for several reasons in the case
    of a formula containing a disjunction. In such a case, fixing one of the
    problems may cause the formula to become satisfiable. *)
type unsatisfied_formula =
  [ `Formula_could_not_be_satisfied of Unsatisfied_formula_hint.t list ]

(** Evaluate filters in an [Opam_filter.filtered_formula] and resolve it to the
    non-post package names from [packages] that satisfy the formula. *)
val filtered_formula_to_package_names
  :  env:Opam_filter.env
  -> packages:Package_version.t Package_name.Map.t
  -> Opam_filter.filtered_formula
  -> (Package_name.t list, unsatisfied_formula) result
