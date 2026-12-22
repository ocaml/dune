open Types

type t

val find : t -> Method.Name.t -> Method.Version.t option
val filter_methods : t -> f:(Method.Name.t -> bool) -> t

(** For each method known by both local and remote, choose the highest common
    version number. Returns [Ok None] if the resulting menu would be empty, or
    [Error method_] if [remote_versions] contains a duplicate method name. *)
val select_common
  :  local_versions:Method.Version.Set.t Method.Name.Map.t
  -> remote_versions:(Method.Name.t * Method.Version.t list) list
  -> (t option, Method.Name.t) result

val of_list
  :  (Method.Name.t * Method.Version.t) list
  -> (t, Method.Name.t * Method.Version.t * Method.Version.t) result

val to_list : t -> (Method.Name.t * Method.Version.t) list
val to_dyn : t -> Dyn.t
