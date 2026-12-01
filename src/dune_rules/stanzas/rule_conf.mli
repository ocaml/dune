open Import

module Job_slots : sig
  type t =
    { deps : Dep_conf.t Bindings.t
    ; action : Loc.t * Dune_lang.Action.t
    }
end

type t =
  { targets : String_with_vars.t Targets_spec.t
  ; deps : Dep_conf.t Bindings.t
  ; action : Loc.t * Dune_lang.Action.t
  ; corrections : Corrections.t option
  ; mode : Rule_mode.t
  ; locks : Locks.t
  ; job_slots : Job_slots.t option
  ; loc : Loc.t
  ; enabled_if : Blang.t
  ; aliases : Alias.Name.t list
  ; package : Package.t option
  }

include Stanza.S with type t := t

val decode : t Dune_sexp.Decoder.t
