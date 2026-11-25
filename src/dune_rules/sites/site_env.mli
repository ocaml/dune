open Import

(** Add dune-site runtime settings ([DUNE_OCAML_STDLIB], [DUNE_OCAML_HARDCODED],
    [DUNE_SOURCEROOT]) and validate any inherited [DUNE_DIR_LOCATIONS] without
    adding legacy staging locations. *)
val add_runtime_env : Context.t -> base:Env.t -> Env.t Memo.t

(** Add legacy [_build/install/<context>/...] site locations for [dune exec],
    deduplicating against any inherited [DUNE_DIR_LOCATIONS]. *)
val add_staging_locations : Context_name.t -> base:Env.t -> Env.t Memo.t

(** Extend an environment with an install environment, prepending its
    install paths and site locations and retaining each location once. *)
val merge_install_envs : Env.t -> Env.t -> Env.t

(** Site locations contributed by [entries] under [root], without fallbacks.
    Share the builder to reuse the computed locations for a layout. If
    locations are contributed, depend on the action's final site binding. *)
val install_env
  :  Context_name.t
  -> root:Path.Build.t
  -> entries:Path.t Install.Entry.Expanded.t Path.Build.Map.t
  -> Env.t Action_builder.t
