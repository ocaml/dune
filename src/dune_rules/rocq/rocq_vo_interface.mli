open Import

(** The interface of a Rocq object file: the digests of its segments, except
    the segment that holds the bodies of opaque constants. A compile that
    forces no opaque body of an imported [.vo] reads only its interface. *)

(** [file vo] is the file that holds the interface of [vo] *)
val file : Path.Build.t -> Path.Build.t

(** The rule that writes [file vo] from [vo] *)
val rule : vo:Path.Build.t -> Action.Full.t Action_builder.With_targets.t
