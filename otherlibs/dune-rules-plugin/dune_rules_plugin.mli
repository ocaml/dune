[@@@alert unstable "The API of this library is not stable and may change without notice."]
[@@@alert "-unstable"]

module Loc = Dune_rpc.Private.Rule_plugin.Loc

(** Normalized workspace-relative source paths and single path components. *)
module Path : sig
  (** A single path component (non-empty, without directory separators, and
      neither ["."] nor [".."]). *)
  module Filename : sig
    type t

    val of_string : string -> t option
    val of_string_exn : string -> t
    val to_string : t -> string
    val equal : t -> t -> bool
    val compare : t -> t -> int
    val remove_extension : t -> t
    val check_suffix : t -> string -> bool
  end

  type t

  (** The workspace root directory. *)
  val root : t

  val is_root : t -> bool
  val parent : t -> t option
  val basename : t -> Filename.t option

  (** [relative base rel] resolves a relative path string [rel] against [base].
      Returns [None] if [rel] is not relative or escapes the workspace root. *)
  val relative : t -> string -> t option

  (** Like {!relative}, raising [Invalid_argument] on invalid or escaping
      paths. *)
  val relative_exn : t -> string -> t

  (** Append a single {!Filename.t} component to a path. *)
  val relative_filename : t -> Filename.t -> t

  (** Path relative to the workspace root (for example ["."] or ["src/foo"]). *)
  val to_string : t -> string

  (** [reach path ~from] formats [path] relative to the directory [from] (for
      example ["a.txt"] or ["../other/a.txt"]). *)
  val reach : t -> from:t -> string

  val equal : t -> t -> bool
  val compare : t -> t -> int
end

module Sexp : sig
  include module type of Dune_rpc.Private.Rule_plugin.Sexp

  val list : t list -> t
  val quoted : string -> t

  (** [var name] constructs the variable percent form [%{name}]. *)
  val var : string -> t

  (** [macro name payload] constructs the macro percent form
      [%{name:payload}]. *)
  val macro : string -> string -> t

  (** [parse_single s] parses a single s-expression in Dune syntax. Raises
      [Invalid_argument] if [s] is not a valid single s-expression. *)
  val parse_single : string -> t

  (** [parse_many s] parses zero or more s-expressions in Dune syntax. Raises
      [Invalid_argument] if [s] contains a syntax error. *)
  val parse_many : string -> t list
end

(** Composable queries sent from a plugin to Dune during rule generation.

    Queries combined with {!both}, {!all}, or {!O.( and+ )} are sent to Dune in
    a single RPC request.

    It is not safe to store or cache queried values across requests: Dune only
    records dependencies for queries performed during the current request, so
    any queried value used to produce stanzas must be re-fetched on every
    request. *)
module Query : sig
  type 'a t

  val return : 'a -> 'a t
  val map : 'a t -> f:('a -> 'b) -> 'b t
  val both : 'a t -> 'b t -> ('a * 'b) t
  val all : 'a t list -> 'a list t

  module O : sig
    val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
    val ( and+ ) : 'a t -> 'b t -> ('a * 'b) t
  end

  (** The source directory containing the invocation. *)
  val directory : Path.t t

  (** The build profile active for the invocation's context. *)
  val profile : string t

  (** The root directory of the enclosing [dune-project]. *)
  val project_root : Path.t t

  (** Look up a variable from the target context's [ocamlc -config] output (for
      example ["version"], ["os_type"], or ["system"]), or [None] if the
      variable is unknown. *)
  val ocaml_config : string -> string option t

  module Dir_contents : sig
    type t =
      { files : Path.Filename.t list
      ; sub_dirs : Path.Filename.t list
      }
  end

  (** Whether a regular source file exists at [path]. Fails if [path] is inside
      the build directory. *)
  val file_exists : Path.t -> bool t

  (** Whether a source directory exists at [path], respecting Dune's [dirs]
      exclusions. Fails if [path] is inside the build directory. *)
  val dir_exists : Path.t -> bool t

  (** Read the contents of a regular source file at [path], or [None] if no
      regular file exists there. Fails if [path] is inside the build
      directory. *)
  val file_contents : Path.t -> string option t

  (** List the files and subdirectories of a source directory at [path],
      respecting Dune's [dirs] exclusions, or [None] if the directory does not
      exist. Both lists are sorted. Fails if [path] is inside the build
      directory. *)
  val read_dir : Path.t -> Dir_contents.t option t
end

(** Raise a located user error that Dune renders directly at [loc] without
    wrapping it as an unexpected plugin failure. *)
val error : loc:Loc.t -> string -> _

(** Read Dune's RPC endpoint from the [DUNE_RPC] environment variable set when
    Dune spawns the plugin. Raises [Invalid_argument] if [DUNE_RPC] is unset. *)
val where_from_env : unit -> Dune_rpc.V1.Where.t

module Make
    (Fiber : Dune_rpc.Private.Fiber)
    (Chan : sig
       type t
     end)
    (_ :
       Dune_rpc.Private.Client.S with type 'a fiber := 'a Fiber.t and type chan := Chan.t) : sig
  module Request : sig
    type t

    val loc : t -> Loc.t

    (** The source directory containing the invocation. *)
    val dir : t -> Path.t

    (** The root directory of the enclosing [dune-project]. *)
    val project_root : t -> Path.t

    val arguments : t -> Sexp.Ast.t list

    (** [decode decoder request] decodes [arguments request] as a sequence of
        s-expressions using [decoder], preserving source locations for error
        reporting. *)
    val decode : 'a Sexp.Decoder.t -> t -> 'a

    (** [query request q] evaluates [q] in Dune in the context of [request].
        Combined queries are batched into a single RPC request; pure queries
        perform no RPC round-trip.

        It is not safe to store or cache queried values across requests. Any
        queried value used to produce stanzas must be re-fetched with [query] on
        every request so Dune tracks its dependencies. *)
    val query : t -> 'a Query.t -> 'a Fiber.t
  end

  (** Serve rule-generation requests on an established RPC channel until Dune
      disconnects. The caller supplies the fiber implementation and drives its
      event loop. Dune provides the client identity in the plugin process's
      environment.

      The callback receives a {!Request.t} for each [(plugin.NAME ...)]
      invocation and returns the stanzas that should replace it. Invocations in
      the same [dune] file are processed in source order; requests from
      different directories may arrive concurrently.

      Errors raised with {!error}, {!Sexp.Decoder}, or [Stdune.User_error.raise]
      are reported directly as user errors at their source location. Other
      uncaught exceptions are reported as plugin failures at the invocation. *)
  val run : Chan.t -> f:(Request.t -> Sexp.t list Fiber.t) -> unit Fiber.t
end
