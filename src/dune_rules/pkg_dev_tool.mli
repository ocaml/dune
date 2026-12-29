open Import
include module type of Dune_pkg.Dev_tool

val install_path_base_dir_name : string

(** The path to the package universe inside the _build directory
    containing the package dependency closure of the tool with the given
    name *)
val universe_install_path : Dune_pkg.Tool_name.t -> Path.Build.t

(** The directory where the given package of the tool with the given name is
    installed *)
val package_target_dir : Dune_pkg.Tool_name.t -> Package.Name.t -> Path.Build.t

(** Where the remote sources of a tool's packages are downloaded *)
val sources_dir : Dune_pkg.Tool_name.t -> Path.Build.t

(** A file whose rule depends on all the packages providing the tools of a tool
    group. It can be requested without knowing the group's lock directory. *)
val installed_marker : Dune_pkg.Tool_name.t -> Path.Build.t

(** [exe_path tool] is the path to the executable for running [tool]. *)
val exe_path : t -> Path.Build.t Memo.t
