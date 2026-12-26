open Types

type 'a t = 'a Decl.Caller.Poll.t

val of_procedure : 'a Decl.Both.Poll.t -> 'a t
val poll : 'a t -> (Id.t, 'a option) Decl.Caller.Request.t
val poll_cancel : 'a t -> Id.t Decl.Caller.Notification.t
