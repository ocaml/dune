module Build_path_prefix_map = Build_path_prefix_map0
module Gc = Gc
module Persistent = Persistent
module Report_error = Report_error
module Stringlike = Stringlike

module type Stringlike = Stringlike_intf.S

open Stdune

val xdg : Xdg.t Lazy.t
val override_xdg : Xdg.t -> unit

(** The directory containing all caches (build and others).
    Set to [$DUNE_CACHE_ROOT] if it exists, or
    [$XDG_CACHE_HOME/dune] otherwise. *)
val cache_root_dir : Path.t Lazy.t

(** The directory inside the build directory containing the dev tools lock
    directories. *)
val dev_tools_lock_dirs : Path.Build.t

val frames_per_second : unit -> int
