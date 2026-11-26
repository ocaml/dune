open Import

type t

type origin =
  { binding : File_binding.Unexpanded.t
  ; dir : Path.Build.t
  ; dst : Path.Local.t
  ; enabled_if : bool Memo.t
  ; package : Package.Name.t option
  }

type where =
  | Install_dir
  | Original_path

(** Force the computation of the internal list of binaries. This is exposed as
    some error checking is only performed during this computation and some
    errors will go unreported unless this computation takes place. *)
val force : t -> unit Memo.t

val bin_dir_basename : Filename.t

(** [local_bin dir] The directory which contains the local binaries viewed by
    rules defined in [dir] *)
val local_bin : Path.Build.t -> Path.Build.t

(** Binaries that are symlinked in the associated .bin directory *)
val local_binaries : t -> File_binding.Expanded.t list Memo.t

(** A named artifact that is looked up in the PATH if not found in the tree If
    the name is an absolute path, it is used as it. *)
val binary
  :  t
  -> ?hint:string
  -> ?where:where
  -> dir:Path.Build.t
  -> loc:Loc.t option
  -> string
  -> Action.Prog.t Memo.t

(** Return the path and installed filename when the selected binary is built
    by dune, from a local package or from the lock directory. *)
val local_binary : t -> dir:Path.Build.t -> string -> (Path.t * Filename.t) option Memo.t

val binary_available : t -> dir:Path.Build.t -> string -> bool Memo.t
val add_binaries : t -> dir:Path.Build.t -> File_binding.Expanded.t list -> t

(** [local_bins] are the binaries the workspace installs. [native_bins] are
    those a lookup name has among the natively built locked packages a
    requester may see; they are loaded by package name, on demand. *)
val create
  :  Context.t
  -> local_bins:origin Appendable_list.t Filename.Map.t Memo.Lazy.t
  -> native_bins:(packages:Package.Name.Selection.t -> Filename.t -> origin list Memo.t)
  -> t

(** Restrict [binary] and [binary_available] to the binaries installed by
    [visible_packages], whether they come from a workspace package or from the
    lock directory. Programs found on the ambient [PATH] and binaries bound by
    [(env (binaries ...))] are unaffected. It replaces any packages added by
    [add_package_deps], so it must be called first. *)
val set_visible_packages : t -> visible_packages:Package.Name.Selection.t -> t

val add_package_deps : t -> Package.Name.Set.t -> t
