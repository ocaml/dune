module Kind : sig
  type t =
    | Process_finish of
        { prog : string
        ; args : string list
        ; dir : string option
        ; exit_code : int
        ; error : string option
        }
    | Process_start of
        { prog : string
        ; args : string list
        ; pid : int option
        }
    | Build_start of { run_id : int option }
    | Build_finish of
        { run_id : int option
        ; outcome : string option
        ; validated : int option
        ; failed : int option
        }
    | Cache of
        { hit : bool
        ; head : string option
        ; reason : string option
        }
    | Gc of
        { heap_words : int option
        ; major_collections : int option
        ; minor_collections : int option
        }
    | Config_exit
    | Generic of (string * string) list
end

type t =
  { cat : string
  ; name : string
  ; ts_ns : int64
  ; dur_ns : int64 option
  ; kind : Kind.t
  }

val of_sexp : Csexp.t -> t option
val summary : t -> string
