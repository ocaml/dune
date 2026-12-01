(** Error reporting *)
open Stdune

(** Reports an error.

    Because dune doesn't stop at the first error, it might end up reporting the
    same error twice about missing libraries for instance. To avoid this, we
    keep a cache of reported errors and ignore errors that have already been
    reported.

    We cache what is actually printed to the screen. *)
val report : Exn_with_backtrace.t -> unit

val report_exception : exn -> unit

(** [user_message exn] is the message {!report} would print for [exn] without
    the backtrace. *)
val user_message : Exn_with_backtrace.t -> User_message.t

val report_backtraces : bool -> unit

(** Raised for errors that have already been reported to the user and shouldn't
    be reported again. This might happen when trying to build a dependency that
    has already failed. *)
exception Already_reported

(** Print the memo stacks of errors. *)
val print_memo_stacks : bool ref

(** Print all Memo frames and their inputs for dependency cycles. *)
val debug_memo_cycles : bool ref

(** Format a list of Memo stack frames into a user-friendly presentation *)
val format_memo_stack : 'a Pp.t list -> 'a Pp.t option

(** Always print backtraces, to help debugging dune itself *)
val debug_backtraces : bool -> unit
