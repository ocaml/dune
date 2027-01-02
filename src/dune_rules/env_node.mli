(** An environment node represents an evaluated (env ..) stanza in a directory. *)

open Import

type t

val make
  :  dir:Path.Build.t
  -> inherit_from:t Memo.Lazy.t option
  -> config_stanza:Dune_env.t
  -> profile:Profile.t
  -> expander:Expander.t Memo.t
  -> default_env:Env.t Memo.t
  -> default_artifacts:Artifacts.t Memo.t
  -> visible_packages:Package.Name.Selection.t Memo.t
  -> lockdir_bin_paths:Path.t list Memo.t
  -> t

val external_env : t -> Env.t Memo.t

(** [external_env] without the directories holding the binaries bound by
    [(env (binaries ...))]. An action merges its own environment into this and
    then adds [local_bin_dirs] on top, so that nothing staged by [(deps ...)]
    shadows a binary the user bound explicitly. *)
val base_env : t -> Env.t Memo.t

(** Directories holding the binaries bound by [(env (binaries ...))], most
    specific first. A directory that sets [PATH] does not inherit them. *)
val local_bin_dirs : t -> Path.t list Memo.t

(** [base_env] with the binaries of the visible lock directory packages added
    to [PATH], and then [local_bin_dirs], so that [(env (binaries ...))] takes
    precedence over them. *)
val context_env : t -> Env.t Memo.t

(** A [.bin] directory on [PATH] contains only binaries bound in that
    directory. Elsewhere, inherited binaries remain explicit build targets. *)
val local_binaries : t -> File_binding.Expanded.t list Memo.t

val artifacts : t -> Artifacts.t Memo.t
