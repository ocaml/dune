open Import

val gen_rules
  :  Context_name.t
  -> dir:Path.Build.t
  -> string list
  -> Build_config.Gen_rules.t Memo.t

(** The sources the engine copies into build directories: a mounted package's
    directories come from its mount, the others from the workspace. *)
module Engine_source_tree : Build_config.Source_tree
