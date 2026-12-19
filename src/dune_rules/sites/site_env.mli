open Import

(** [add_packages_env context ~base dune_file packages]
    Modify [base] in [context] to include the site locations discovered from
    [packages] and [dune_file] *)
val add_packages_env
  :  Context_name.t
  -> base:Env.t
  -> Dune_file.t list
  -> Package.t Dune_lang.Package_name.Map.t
  -> Env.t Memo.t

(** If [DUNE_DIR_LOCATIONS] in [env] references paths inside the build
    directory, return a structured {!Action.Full.Env_update.t} so those paths
    are relocated when running inside a sandbox. *)
val relocatable_env_update : Env.t -> Action.Full.Env_update.t option
