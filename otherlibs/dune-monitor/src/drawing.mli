open Import

module Size : sig
  type t =
    { width : int
    ; height : int
    }

  val of_pair : int * int -> t
  val to_pair : t -> int * int
end

val sanitize_string : string -> string
val hsnap_or_leave : width:int -> I.t -> I.t
val vsnap_or_leave : height:int -> I.t -> I.t
val diagnostic_pp : Dune_rpc.Private.Diagnostic.t -> User_message.Style.t Pp.t
val pp_to_plain_string : margin:int -> _ Pp.t -> string
val pp_to_image : w:int -> User_message.Style.t Pp.t -> I.t
val horizontal_rule : ascii:bool -> attr:A.t -> w:int -> I.t

val box_with_title
  :  ascii:bool
  -> attr:A.t
  -> title:string
  -> title_attr:A.t
  -> I.t
  -> I.t

val centered_box
  :  ascii:bool
  -> attr:A.t
  -> title:string
  -> title_attr:A.t
  -> size:Size.t
  -> I.t
  -> I.t
