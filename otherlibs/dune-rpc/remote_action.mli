open Import

module Inline_file : sig
  type t =
    { path : string
    ; content : string
    ; executable : bool
    }
end

module Output_target : sig
  type t =
    | Capture
    | Ignore
    | File of
        { path : string
        ; executable : bool
        }
end

module Stderr_target : sig
  type t =
    | Same_as_stdout
    | Output of Output_target.t
end

module Request : sig
  module Ready : sig
    type t = { name : string }
  end

  module Exec_rule : sig
    (** Whole-rule remote execution request.

        Path conventions:
        - [output_root] is the absolute build root on the host filesystem where
          build inputs live and where outputs and redirected stdout/stderr files
          are written.
        - [working_dir], [input_files], [input_dirs], [output_files],
          [output_directories], and [File.path] in [stdout_to]/[stderr_to] are
          relative to the execution root (with [""] denoting the root itself).
        - [input_files] resolve to host paths under [output_root] (each may be a
          regular file or a directory target).
        - [input_dirs] ensure empty directories exist in the virtual root.
        - [input_copies] map [(virtual_rel_path, abs_host_source)] overrides.
        - [input_inlines] place inline file overrides in the virtual root.
          [input_copies] and [input_inlines] have disjoint virtual paths and
          override [input_files].
        - [prog] is either an absolute path or relative to the execution root.
        - [args] are passed verbatim to [prog] running with CWD [working_dir]. *)
    type t =
      { run_id : int
      ; rule_digest : string
      ; output_root : string
      ; working_dir : string
      ; prog : string
      ; args : string list
      ; env : (string * string) list
      ; input_files : string list
      ; input_dirs : string list
      ; input_copies : (string * string) list
      ; input_inlines : Inline_file.t list
      ; stdout_to : Output_target.t
      ; stderr_to : Stderr_target.t
      ; output_files : string list
      ; output_directories : string list
      ; do_not_cache : bool
      ; skip_cache_lookup : bool
      }

    module Completed : sig
      type t =
        { exit_code : int
        ; stdout : string
        ; stderr : string
        ; cached : bool
        ; trace_args : (string * string) list
        }
    end

    module Timed_out : sig
      type t =
        { stdout : string
        ; stderr : string
        }
    end

    type outcome =
      | Completed of Completed.t
      | Timed_out of Timed_out.t
      | Cancelled
      | Failed of string

    val sexp : t Conv.value
    val outcome_sexp : outcome Conv.value
  end

  module Cancel_build : sig
    type t = { run_id : int }
  end

  module Finish_build : sig
    type t = { run_id : int }
  end
end

module Decl : sig
  val ready : (Request.Ready.t, unit) Types.Decl.Request.t
  val exec_rule : (Request.Exec_rule.t, Request.Exec_rule.outcome) Types.Decl.Request.t
  val cancel_build : (Request.Cancel_build.t, unit) Types.Decl.Request.t
  val finish_build : (Request.Finish_build.t, unit) Types.Decl.Request.t
end
