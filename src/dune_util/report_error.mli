(** Error reporting *)
open Stdune

(** Reports an error.

    This function does not cache or deduplicate reported errors; per-run
    deduplication is handled by callers such as [Memo.Error_handler]. *)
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
