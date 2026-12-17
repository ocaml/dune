(** General dune configuration library for non user facing configuration.

    The configuration available through this module is non user facing and is
    subject to change without warning. *)

(** A configuration value. All configuration values have a name and can be
    configured with the environment variable "DUNE_CONFIG__$name" where [$name]
    is the configuration option's name in uppercase *)
type 'a t

(** [make ~name ~of_string ~default] registers a config value called [name],
    parsed using [of_string], defaulting to [default]. *)
val make : name:string -> of_string:(string -> ('a, string) result) -> default:'a -> 'a t

val make_toggle : name:string -> default:Toggle.t -> Toggle.t t
val make_toggle_lazy_init : name:string -> default:Toggle.t -> Toggle.t t

(** [is_initialized ()] returns whether [init] has been called *)
val is_initialized : unit -> bool

(** [get t] return the value of the configuration for [t] *)
val get : 'a t -> 'a

(** should dune acquire the global lock before building *)
val global_lock : Toggle.t t

(** whether dune should optimize file copying on Linux/MacOS *)
val copy_file : [ `Portable | `Best ] t

(** Compute digests of files in a background thread *)
val background_digests : Toggle.t t

(** Build and destroy sandboxes in background threads *)
val background_sandboxes : Toggle.t t

(** How many rules can restore from the shared cache in background threads at
    the same time. [0] restores in the scheduler thread, one rule at a time. A
    positive number is the limit. [-1] sets no limit other than the size of the
    thread pool. This applies only when the cache storage mode is [copy]. *)
val background_shared_cache_restore : int t

(** How many rules can copy their targets to the shared cache in background
    threads at the same time. The values have the same meaning as for
    [background_shared_cache_restore]. This applies only when the cache
    storage mode is [copy]. *)
val background_shared_cache_store : int t

(** Run file operations when executing rules in background threads *)
val background_file_system_operations_in_rule_execution : Toggle.t t

(** Whether to use the threaded console. *)
val threaded_console : Toggle.t t

(** The number of frames per second for the threaded console. *)
val threaded_console_frames_per_second : [ `Default | `Custom of int ] t

(** Before any configuration value is accessed, this function must be called
    with all the configuration values from the relevant config file
    ([dune-workspace], or [dune-config]).

    Note that environment variables take precedence over the values passed here
    for easy overriding. *)
val init : (Loc.t * string) String.Map.t -> unit
