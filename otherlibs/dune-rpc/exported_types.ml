open Import

module Loc = struct
  type t = Stdune.Lexbuf.Loc.t =
    { start : Lexing.position
    ; stop : Lexing.position
    }

  let start t = t.start
  let stop t = t.stop

  let pos_sexp =
    let open Conv in
    record
      (Record.make (fun pos_fname pos_lnum pos_bol pos_cnum ->
         { Lexing.pos_fname; pos_lnum; pos_bol; pos_cnum })
       |> Record.field "pos_fname" (required string) ~get:(fun { Lexing.pos_fname; _ } ->
         pos_fname)
       |> Record.field "pos_lnum" (required int) ~get:(fun { Lexing.pos_lnum; _ } ->
         pos_lnum)
       |> Record.field "pos_bol" (required int) ~get:(fun { Lexing.pos_bol; _ } ->
         pos_bol)
       |> Record.field "pos_cnum" (required int) ~get:(fun { Lexing.pos_cnum; _ } ->
         pos_cnum)
       |> Record.finish)
  ;;

  let sexp =
    let open Conv in
    record
      (Record.make (fun start stop -> { start; stop })
       |> Record.field "start" (required pos_sexp) ~get:start
       |> Record.field "stop" (required pos_sexp) ~get:stop
       |> Record.finish)
  ;;
end

module Ansi_color = struct
  module RGB8 = struct
    include Stdune.Ansi_color.RGB8

    let sexp =
      Conv.iso Conv.char Stdune.Ansi_color.RGB8.of_char Stdune.Ansi_color.RGB8.to_char
    ;;
  end

  module RGB24 = struct
    include Stdune.Ansi_color.RGB24

    let sexp =
      Conv.iso Conv.int Stdune.Ansi_color.RGB24.of_int Stdune.Ansi_color.RGB24.to_int
    ;;
  end

  module Style = struct
    type t = Stdune.Ansi_color.Style.t

    let sexp =
      let open Conv in
      let fg_default = constr "Fg_default" unit (fun () -> `Fg_default) in
      let fg_black = constr "Fg_black" unit (fun () -> `Fg_black) in
      let fg_red = constr "Fg_red" unit (fun () -> `Fg_red) in
      let fg_green = constr "Fg_green" unit (fun () -> `Fg_green) in
      let fg_yellow = constr "Fg_yellow" unit (fun () -> `Fg_yellow) in
      let fg_blue = constr "Fg_blue" unit (fun () -> `Fg_blue) in
      let fg_magenta = constr "Fg_magenta" unit (fun () -> `Fg_magenta) in
      let fg_cyan = constr "Fg_cyan" unit (fun () -> `Fg_cyan) in
      let fg_white = constr "Fg_white" unit (fun () -> `Fg_white) in
      let fg_bright_black = constr "Fg_bright_black" unit (fun () -> `Fg_bright_black) in
      let fg_bright_red = constr "Fg_bright_red" unit (fun () -> `Fg_bright_red) in
      let fg_bright_green = constr "Fg_bright_green" unit (fun () -> `Fg_bright_green) in
      let fg_bright_yellow =
        constr "Fg_bright_yellow" unit (fun () -> `Fg_bright_yellow)
      in
      let fg_bright_blue = constr "Fg_bright_blue" unit (fun () -> `Fg_bright_blue) in
      let fg_bright_magenta =
        constr "Fg_bright_magenta" unit (fun () -> `Fg_bright_magenta)
      in
      let fg_bright_cyan = constr "Fg_bright_cyan" unit (fun () -> `Fg_bright_cyan) in
      let fg_bright_white = constr "Fg_bright_white" unit (fun () -> `Fg_bright_white) in
      let fg_8_bit_color =
        constr "Fg_8_bit_color" RGB8.sexp (fun c -> `Fg_8_bit_color c)
      in
      let fg_24_bit_color =
        constr "Fg_24_bit_color" RGB24.sexp (fun c -> `Fg_24_bit_color c)
      in
      let bg_default = constr "Bg_default" unit (fun () -> `Bg_default) in
      let bg_black = constr "Bg_black" unit (fun () -> `Bg_black) in
      let bg_red = constr "Bg_red" unit (fun () -> `Bg_red) in
      let bg_green = constr "Bg_green" unit (fun () -> `Bg_green) in
      let bg_yellow = constr "Bg_yellow" unit (fun () -> `Bg_yellow) in
      let bg_blue = constr "Bg_blue" unit (fun () -> `Bg_blue) in
      let bg_magenta = constr "Bg_magenta" unit (fun () -> `Bg_magenta) in
      let bg_cyan = constr "Bg_cyan" unit (fun () -> `Bg_cyan) in
      let bg_white = constr "Bg_white" unit (fun () -> `Bg_white) in
      let bg_bright_black = constr "Bg_bright_black" unit (fun () -> `Bg_bright_black) in
      let bg_bright_red = constr "Bg_bright_red" unit (fun () -> `Bg_bright_red) in
      let bg_bright_green = constr "Bg_bright_green" unit (fun () -> `Bg_bright_green) in
      let bg_bright_yellow =
        constr "Bg_bright_yellow" unit (fun () -> `Bg_bright_yellow)
      in
      let bg_bright_blue = constr "Bg_bright_blue" unit (fun () -> `Bg_bright_blue) in
      let bg_bright_magenta =
        constr "Bg_bright_magenta" unit (fun () -> `Bg_bright_magenta)
      in
      let bg_bright_cyan = constr "Bg_bright_cyan" unit (fun () -> `Bg_bright_cyan) in
      let bg_bright_white = constr "Bg_bright_white" unit (fun () -> `Bg_bright_white) in
      let bg_8_bit_color =
        constr "Bg_8_bit_color" RGB8.sexp (fun c -> `Bg_8_bit_color c)
      in
      let bg_24_bit_color =
        constr "Bg_24_bit_color" RGB24.sexp (fun c -> `Bg_24_bit_color c)
      in
      let bold = constr "Bold" unit (fun () -> `Bold) in
      let dim = constr "Dim" unit (fun () -> `Dim) in
      let italic = constr "Italic" unit (fun () -> `Italic) in
      let underline = constr "Underline" unit (fun () -> `Underline) in
      sum
        [ econstr fg_default
        ; econstr fg_black
        ; econstr fg_red
        ; econstr fg_green
        ; econstr fg_yellow
        ; econstr fg_blue
        ; econstr fg_magenta
        ; econstr fg_cyan
        ; econstr fg_white
        ; econstr fg_bright_black
        ; econstr fg_bright_red
        ; econstr fg_bright_green
        ; econstr fg_bright_yellow
        ; econstr fg_bright_blue
        ; econstr fg_bright_magenta
        ; econstr fg_bright_cyan
        ; econstr fg_bright_white
        ; econstr fg_8_bit_color
        ; econstr fg_24_bit_color
        ; econstr bg_default
        ; econstr bg_black
        ; econstr bg_red
        ; econstr bg_green
        ; econstr bg_yellow
        ; econstr bg_blue
        ; econstr bg_magenta
        ; econstr bg_cyan
        ; econstr bg_white
        ; econstr bg_bright_black
        ; econstr bg_bright_red
        ; econstr bg_bright_green
        ; econstr bg_bright_yellow
        ; econstr bg_bright_blue
        ; econstr bg_bright_magenta
        ; econstr bg_bright_cyan
        ; econstr bg_bright_white
        ; econstr bg_8_bit_color
        ; econstr bg_24_bit_color
        ; econstr bold
        ; econstr dim
        ; econstr italic
        ; econstr underline
        ]
        (function
          | `Fg_default -> case () fg_default
          | `Fg_black -> case () fg_black
          | `Fg_red -> case () fg_red
          | `Fg_green -> case () fg_green
          | `Fg_yellow -> case () fg_yellow
          | `Fg_blue -> case () fg_blue
          | `Fg_magenta -> case () fg_magenta
          | `Fg_cyan -> case () fg_cyan
          | `Fg_white -> case () fg_white
          | `Fg_bright_black -> case () fg_bright_black
          | `Fg_bright_red -> case () fg_bright_red
          | `Fg_bright_green -> case () fg_bright_green
          | `Fg_bright_yellow -> case () fg_bright_yellow
          | `Fg_bright_blue -> case () fg_bright_blue
          | `Fg_bright_magenta -> case () fg_bright_magenta
          | `Fg_bright_cyan -> case () fg_bright_cyan
          | `Fg_bright_white -> case () fg_bright_white
          | `Fg_8_bit_color c -> case c fg_8_bit_color
          | `Fg_24_bit_color c -> case c fg_24_bit_color
          | `Bg_default -> case () bg_default
          | `Bg_black -> case () bg_black
          | `Bg_red -> case () bg_red
          | `Bg_green -> case () bg_green
          | `Bg_yellow -> case () bg_yellow
          | `Bg_blue -> case () bg_blue
          | `Bg_magenta -> case () bg_magenta
          | `Bg_cyan -> case () bg_cyan
          | `Bg_white -> case () bg_white
          | `Bg_bright_black -> case () bg_bright_black
          | `Bg_bright_red -> case () bg_bright_red
          | `Bg_bright_green -> case () bg_bright_green
          | `Bg_bright_yellow -> case () bg_bright_yellow
          | `Bg_bright_blue -> case () bg_bright_blue
          | `Bg_bright_magenta -> case () bg_bright_magenta
          | `Bg_bright_cyan -> case () bg_bright_cyan
          | `Bg_bright_white -> case () bg_bright_white
          | `Bg_8_bit_color c -> case c bg_8_bit_color
          | `Bg_24_bit_color c -> case c bg_24_bit_color
          | `Bold -> case () bold
          | `Dim -> case () dim
          | `Italic -> case () italic
          | `Underline -> case () underline)
    ;;
  end
end

module Pp = struct
  include Stdune.Pp

  type 'a tag_encoding =
    { constr : 'a Ast.t Conv.econstr
    ; case : 'a -> 'a Ast.t -> Conv.case
    }

  let sexp_with_tag make_tag =
    let open Conv in
    let open Pp.Ast in
    let nop = constr "Nop" unit (fun () -> Nop) in
    let verbatim = constr "Verbatim" string (fun s -> Verbatim s) in
    let char = constr "Char" char (fun c -> Char c) in
    let newline = constr "Newline" unit (fun () -> Newline) in
    let t =
      fixpoint (fun t ->
        let text = constr "Text" string (fun s -> Text s) in
        let seq = constr "Seq" (pair t t) (fun (x, y) -> Seq (x, y)) in
        let concat = constr "Concat" (pair t (list t)) (fun (x, y) -> Concat (x, y)) in
        let box = constr "Box" (pair int t) (fun (x, y) -> Box (x, y)) in
        let vbox = constr "Vbox" (pair int t) (fun (x, y) -> Vbox (x, y)) in
        let hbox = constr "Hbox" t (fun t -> Hbox t) in
        let hvbox = constr "Hvbox" (pair int t) (fun (x, y) -> Hvbox (x, y)) in
        let hovbox = constr "Hovbox" (pair int t) (fun (x, y) -> Hovbox (x, y)) in
        let break =
          constr
            "Break"
            (pair (triple string int string) (triple string int string))
            (fun (x, y) -> Break (x, y))
        in
        let tag = make_tag t in
        sum
          [ econstr nop
          ; econstr verbatim
          ; econstr char
          ; econstr newline
          ; econstr text
          ; econstr seq
          ; econstr concat
          ; econstr box
          ; econstr vbox
          ; econstr hbox
          ; econstr hvbox
          ; econstr hovbox
          ; econstr break
          ; tag.constr
          ]
          (function
            | Nop -> case () nop
            | Seq (x, y) -> case (x, y) seq
            | Concat (x, y) -> case (x, y) concat
            | Box (i, t) -> case (i, t) box
            | Vbox (i, t) -> case (i, t) vbox
            | Hbox t -> case t hbox
            | Hvbox (i, t) -> case (i, t) hvbox
            | Hovbox (i, t) -> case (i, t) hovbox
            | Verbatim s -> case s verbatim
            | Char c -> case c char
            | Break (x, y) -> case (x, y) break
            | Newline -> case () newline
            | Text s -> case s text
            | Tag (s, t) -> tag.case s t))
    in
    iso t Pp.of_ast Pp.to_ast
  ;;

  let sexp (conv_tag : 'a Conv.value) : 'a Pp.t Conv.value =
    sexp_with_tag (fun t ->
      let open Conv in
      let constr = constr "Tag" (pair conv_tag t) (fun (s, t) -> Ast.Tag (s, t)) in
      { constr = econstr constr; case = (fun s t -> case (s, t) constr) })
  ;;
end

module User_message = struct
  include Stdune.User_message

  module Style = struct
    type t = Stdune.User_message.Style.t =
      | Loc
      | Error
      | Warning
      | Kwd
      | Id
      | Prompt
      | Hint
      | Details
      | Ok
      | Debug
      | Success
      | Ansi_styles of Ansi_color.Style.t list

    let sexp =
      let open Conv in
      let loc = constr "Loc" unit (fun () -> Loc) in
      let error = constr "Error" unit (fun () -> Error) in
      let warning = constr "Warning" unit (fun () -> Warning) in
      let kwd = constr "Kwd" unit (fun () -> Kwd) in
      let id = constr "Id" unit (fun () -> Id) in
      let prompt = constr "Prompt" unit (fun () -> Prompt) in
      let hint = constr "Hint" unit (fun () -> Hint) in
      let details = constr "Details" unit (fun () -> Details) in
      let ok = constr "Ok" unit (fun () -> Ok) in
      let debug = constr "Debug" unit (fun () -> Debug) in
      let success = constr "Success" unit (fun () -> Success) in
      let ansi_styles =
        constr "Ansi_styles" (list Ansi_color.Style.sexp) (fun l -> Ansi_styles l)
      in
      sum
        [ econstr loc
        ; econstr error
        ; econstr warning
        ; econstr kwd
        ; econstr id
        ; econstr prompt
        ; econstr hint
        ; econstr details
        ; econstr ok
        ; econstr debug
        ; econstr success
        ; econstr ansi_styles
        ]
        (function
          | Loc -> case () loc
          | Error -> case () error
          | Warning -> case () warning
          | Kwd -> case () kwd
          | Id -> case () id
          | Prompt -> case () prompt
          | Hint -> case () hint
          | Details -> case () details
          | Ok -> case () ok
          | Debug -> case () debug
          | Success -> case () success
          | Ansi_styles l -> case l ansi_styles)
    ;;
  end

  let sexp_without_annots =
    let open Conv in
    let sexp_pp = Pp.sexp Style.sexp in
    record
      (Record.make (fun loc paragraphs hints context dir ->
         let loc = Option.map loc ~f:Import.Loc.of_lexbuf_loc in
         { loc
         ; paragraphs
         ; hints
         ; context
         ; dir
         ; compound = []
         ; needs_stack_trace = false
         ; has_embedded_location = false
         ; promotion = None
         })
       |> Record.field "loc" (optional Loc.sexp) ~get:(fun { loc; _ } ->
         Option.map loc ~f:Import.Loc.to_lexbuf_loc)
       |> Record.field
            "paragraphs"
            (required (list sexp_pp))
            ~get:(fun { paragraphs; _ } -> paragraphs)
       |> Record.field "hints" (required (list sexp_pp)) ~get:(fun { hints; _ } -> hints)
       |> Record.field "context" (optional string) ~get:(fun { context; _ } -> context)
       |> Record.field "dir" (optional string) ~get:(fun { dir; _ } -> dir)
       |> Record.finish)
  ;;
end

module Target = struct
  type t =
    | Path of string
    | Alias of string
    | Library of string
    | Executables of string list
    | Preprocess of string list
    | Loc of Loc.t

  let sexp =
    let open Conv in
    let path = constr "Path" string (fun p -> Path p) in
    let alias = constr "Alias" string (fun a -> Alias a) in
    let lib = constr "Library" string (fun l -> Library l) in
    let executables = constr "Executables" (list string) (fun es -> Executables es) in
    let preprocess = constr "Preprocess" (list string) (fun ps -> Preprocess ps) in
    let loc = constr "Loc" Loc.sexp (fun l -> Loc l) in
    sum
      [ econstr path
      ; econstr alias
      ; econstr lib
      ; econstr executables
      ; econstr preprocess
      ; econstr loc
      ]
      (function
        | Path p -> case p path
        | Alias a -> case a alias
        | Library l -> case l lib
        | Executables es -> case es executables
        | Preprocess ps -> case ps preprocess
        | Loc l -> case l loc)
  ;;
end

module Path = struct
  type t = string

  let sexp = Conv.string
  let dune_root = "."
  let to_string_absolute x = x

  let absolute abs =
    if Filename.is_relative abs
    then
      Code_error.raise
        "Path.absolute: accepts only absolute paths"
        [ "abs", Dyn.string abs ];
    abs
  ;;

  let relative = Filename.concat
end

(* This has a subtle difference with [Pp.sexp] in how we serialise tags. *)
let sexp_pp_unit : unit Pp.t Conv.value =
  Pp.sexp_with_tag (fun t ->
    let open Conv in
    let constr = constr "Tag" t (fun t -> Pp.Ast.Tag ((), t)) in
    { Pp.constr = econstr constr; case = (fun () t -> case t constr) })
;;

module Diagnostic = struct
  type severity = Stdune.User_message.Severity.t =
    | Error
    | Warning

  module Promotion = struct
    type t =
      { in_build : string
      ; in_source : string
      }

    let in_build t = t.in_build
    let in_source t = t.in_source

    let sexp =
      let open Conv in
      record
        (Record.make (fun in_build in_source -> { in_build; in_source })
         |> Record.field "in_build" (required string) ~get:in_build
         |> Record.field "in_source" (required string) ~get:in_source
         |> Record.finish)
    ;;
  end

  module Id = struct
    type t = int

    let compare (a : t) (b : t) = Int.compare a b
    let equal (a : t) (b : t) = Int.equal a b
    let hash (t : t) = Int.hash t
    let create t : t = t
    let to_int (t : t) : int = t
    let sexp = Conv.int
  end

  module Related = struct
    type t =
      { message : User_message.Style.t Pp.t
      ; loc : Loc.t
      }

    let message t = t.message |> Pp.map_tags ~f:(fun _ -> ())
    let message_with_style t = t.message
    let loc t = t.loc

    let sexp =
      let open Conv in
      record
        (Record.make (fun loc message -> { loc; message })
         |> Record.field "loc" (required Loc.sexp) ~get:loc
         |> Record.field
              "message"
              (required (Pp.sexp User_message.Style.sexp))
              ~get:message_with_style
         |> Record.finish)
    ;;
  end

  type ('message, 'related) fields =
    { targets : Target.t list
    ; id : Id.t
    ; message : 'message
    ; loc : Loc.t option
    ; severity : severity option
    ; promotion : Promotion.t list
    ; directory : string option
    ; related : 'related list
    }

  type t = (User_message.Style.t Pp.t, Related.t) fields

  let loc t = t.loc
  let message t = t.message |> Pp.map_tags ~f:(fun _ -> ())
  let message_with_style t = t.message
  let severity t = t.severity
  let promotion t = t.promotion
  let targets t = t.targets
  let directory t = t.directory
  let related t = t.related
  let id t = t.id

  let sexp_severity =
    let open Conv in
    enum [ "error", Error; "warning", Warning ]
  ;;

  let severity_to_dyn = function
    | Error -> Dyn.string "error"
    | Warning -> Dyn.string "warning"
  ;;

  let sexp_fields ~message ~related =
    let open Conv in
    record
      (Record.make (fun targets message loc severity promotion directory id related ->
         { targets; message; loc; severity; promotion; directory; id; related })
       |> Record.field "targets" (required (list Target.sexp)) ~get:targets
       |> Record.field "message" (required message) ~get:message_with_style
       |> Record.field "loc" (optional Loc.sexp) ~get:loc
       |> Record.field "severity" (optional sexp_severity) ~get:severity
       |> Record.field "promotion" (required (list Promotion.sexp)) ~get:promotion
       |> Record.field "directory" (optional string) ~get:directory
       |> Record.field "id" (required Id.sexp) ~get:id
       |> Record.field "related" (required (list related)) ~get:(fun t -> t.related)
       |> Record.finish)
  ;;

  let sexp = sexp_fields ~message:(Pp.sexp User_message.Style.sexp) ~related:Related.sexp
  let to_dyn t = Sexp.to_dyn (Conv.to_sexp sexp t)

  let to_user_message t =
    let loc = Option.map t.loc ~f:Stdune.Loc.of_lexbuf_loc in
    Stdune.User_message.make ?loc [ t.message ]
  ;;

  module Event = struct
    type nonrec t =
      | Add of t
      | Remove of t

    let sexp =
      let diagnostic = sexp in
      let open Conv in
      let add = constr "Add" diagnostic (fun a -> Add a) in
      let remove = constr "Remove" diagnostic (fun a -> Remove a) in
      sum
        [ econstr add; econstr remove ]
        (function
          | Add t -> case t add
          | Remove t -> case t remove)
    ;;

    let to_dyn t = Sexp.to_dyn (Conv.to_sexp sexp t)
  end
end

module Progress = struct
  type t =
    | Waiting
    | In_progress of
        { complete : int
        ; remaining : int
        ; failed : int
        ; running_jobs : int
        ; goals : int
        ; run : int option
        ; started_at : float option
        ; action_duration : float
        }
    | Failed
    | Interrupted
    | Success

  type in_progress =
    { complete : int
    ; remaining : int
    ; failed : int
    ; running_jobs : int
    ; goals : int
    ; run : int option
    ; started_at : float option
    ; action_duration : float
    }

  let make_sexp fields =
    let open Conv in
    let waiting = constr "waiting" unit (fun () -> Waiting) in
    let failed = constr "failed" unit (fun () -> Failed) in
    let interrupted = constr "interrupted" unit (fun () -> Interrupted) in
    let success = constr "success" unit (fun () -> Success) in
    let in_progress =
      constr
        "in_progress"
        (record fields)
        (fun
            { complete
            ; remaining
            ; failed
            ; running_jobs
            ; goals
            ; run
            ; started_at
            ; action_duration
            }
           ->
           In_progress
             { complete
             ; remaining
             ; failed
             ; running_jobs
             ; goals
             ; run
             ; started_at
             ; action_duration
             })
    in
    sum
      [ econstr waiting
      ; econstr failed
      ; econstr interrupted
      ; econstr success
      ; econstr in_progress
      ]
      (function
        | Waiting -> case () waiting
        | In_progress
            { complete
            ; remaining
            ; failed
            ; running_jobs
            ; goals
            ; run
            ; started_at
            ; action_duration
            } ->
          case
            { complete
            ; remaining
            ; failed
            ; running_jobs
            ; goals
            ; run
            ; started_at
            ; action_duration
            }
            in_progress
        | Failed -> case () failed
        | Interrupted -> case () interrupted
        | Success -> case () success)
  ;;

  let legacy_in_progress ~complete ~remaining ~failed =
    { complete
    ; remaining
    ; failed
    ; running_jobs = 0
    ; goals = 0
    ; run = None
    ; started_at = None
    ; action_duration = 0.
    }
  ;;

  let sexp_v1 =
    let open Conv in
    make_sexp
      (Record.make (fun complete remaining ->
         legacy_in_progress ~complete ~remaining ~failed:0)
       |> Record.field "complete" (required int) ~get:(fun { complete; _ } -> complete)
       |> Record.field "remaining" (required int) ~get:(fun { remaining; _ } -> remaining)
       |> Record.finish)
  ;;

  let sexp_v2 =
    let open Conv in
    make_sexp
      (Record.make (fun complete remaining failed ->
         legacy_in_progress ~complete ~remaining ~failed)
       |> Record.field "complete" (required int) ~get:(fun { complete; _ } -> complete)
       |> Record.field "remaining" (required int) ~get:(fun { remaining; _ } -> remaining)
       |> Record.field "failed" (required int) ~get:(fun { failed; _ } -> failed)
       |> Record.finish)
  ;;

  let sexp =
    let open Conv in
    make_sexp
      (Record.make
         (fun
             complete
              remaining
              failed
              running_jobs
              goals
              run
              started_at
              action_duration
            ->
            { complete
            ; remaining
            ; failed
            ; running_jobs
            ; goals
            ; run
            ; started_at
            ; action_duration
            })
       |> Record.field "complete" (required int) ~get:(fun { complete; _ } -> complete)
       |> Record.field "remaining" (required int) ~get:(fun { remaining; _ } -> remaining)
       |> Record.field "failed" (required int) ~get:(fun { failed; _ } -> failed)
       |> Record.field "running_jobs" (required int) ~get:(fun { running_jobs; _ } ->
         running_jobs)
       |> Record.field "goals" (required int) ~get:(fun { goals; _ } -> goals)
       |> Record.field "run" (optional int) ~get:(fun { run; _ } -> run)
       |> Record.field "started_at" (optional float) ~get:(fun { started_at; _ } ->
         started_at)
       |> Record.field
            "action_duration"
            (required float)
            ~get:(fun { action_duration; _ } -> action_duration)
       |> Record.finish)
  ;;
end

module Message = struct
  type t =
    { payload : Sexp.t option
    ; message : string
    }

  let payload t = t.payload
  let message t = t.message

  let sexp =
    let open Conv in
    record
      (Record.make (fun payload message -> { payload; message })
       |> Record.field "payload" (optional sexp) ~get:payload
       |> Record.field "message" (required string) ~get:message
       |> Record.finish)
  ;;

  let to_sexp_unversioned = Conv.to_sexp sexp
end

module Job = struct
  module Id = Diagnostic.Id

  type t =
    { id : Id.t
    ; pid : int
    ; description : unit Pp.t
    ; started_at : float
    }

  let id t = t.id
  let pid t = t.pid
  let description t = t.description
  let started_at t = t.started_at

  let sexp =
    let open Conv in
    record
      (Record.make (fun id pid description started_at ->
         { id; pid; description; started_at })
       |> Record.field "id" (required Id.sexp) ~get:id
       |> Record.field "pid" (required int) ~get:pid
       |> Record.field "description" (required sexp_pp_unit) ~get:description
       |> Record.field "started_at" (required float) ~get:started_at
       |> Record.finish)
  ;;

  module Event = struct
    type nonrec t =
      | Start of t
      | Stop of Id.t

    let sexp =
      let job = sexp in
      let open Conv in
      let start = constr "Start" job (fun a -> Start a) in
      let stop = constr "Stop" Id.sexp (fun a -> Stop a) in
      sum
        [ econstr start; econstr stop ]
        (function
          | Start t -> case t start
          | Stop t -> case t stop)
    ;;
  end
end

module Job_output = struct
  module Request = struct
    type t =
      { id : Job.Id.t
      ; max_bytes : int
      }

    let id t = t.id
    let max_bytes t = t.max_bytes

    let sexp =
      let open Conv in
      record
        (Record.make (fun id max_bytes -> { id; max_bytes })
         |> Record.field "id" (required Job.Id.sexp) ~get:id
         |> Record.field "max_bytes" (required int) ~get:max_bytes
         |> Record.finish)
    ;;
  end

  type t =
    { stdout : string
    ; stderr : string
    ; stdout_truncated : bool
    ; stderr_truncated : bool
    }

  let stdout t = t.stdout
  let stderr t = t.stderr
  let stdout_truncated t = t.stdout_truncated
  let stderr_truncated t = t.stderr_truncated

  let sexp =
    let open Conv in
    record
      (Record.make (fun stdout stderr stdout_truncated stderr_truncated ->
         { stdout; stderr; stdout_truncated; stderr_truncated })
       |> Record.field "stdout" (required string) ~get:stdout
       |> Record.field "stderr" (required string) ~get:stderr
       |> Record.field "stdout_truncated" (required bool) ~get:stdout_truncated
       |> Record.field "stderr_truncated" (required bool) ~get:stderr_truncated
       |> Record.finish)
  ;;
end

module Compound_user_error = struct
  type t = Stdune.User_message.Compound.t =
    { main : User_message.t
    ; related : User_message.t list
    ; severity : Diagnostic.severity
    }

  let create ~main ~related ~severity =
    let () =
      List.iter related ~f:(fun (related : User_message.t) ->
        match related.loc with
        | Some _ -> ()
        | None ->
          Code_error.raise
            "related messages must have locations"
            [ "related", String (Stdune.User_message.to_string related) ])
    in
    { main; related; severity }
  ;;

  let sexp =
    let open Conv in
    record
      (Record.make (fun main related severity -> create ~main ~related ~severity)
       |> Record.field
            "main"
            (required User_message.sexp_without_annots)
            ~get:(fun { main; _ } -> main)
       |> Record.field
            "related"
            (required (list User_message.sexp_without_annots))
            ~get:(fun { related; _ } -> related)
       |> Record.field
            "severity"
            (required Diagnostic.sexp_severity)
            ~get:(fun { severity; _ } -> severity)
       |> Record.finish)
  ;;

  let to_dyn { main; related; severity } =
    let open Dyn in
    record
      [ "main", string (Stdune.User_message.to_string main)
      ; "related", (list string) (List.map related ~f:Stdune.User_message.to_string)
      ; "severity", Diagnostic.severity_to_dyn severity
      ]
  ;;

  let make ~main ~related = create ~main ~related ~severity:Error
  let make_with_severity ~main ~related ~severity = create ~main ~related ~severity

  let make_loc ~dir { Ocamlc_loc.path; chars; lines } : Stdune.Loc.t =
    let pos_fname =
      let dir = Stdune.Path.drop_optional_build_context_maybe_sandboxed dir in
      Stdune.Path.to_absolute_filename (Stdune.Path.relative dir path)
    in
    let pos_lnum_start, pos_lnum_stop =
      match lines with
      | Single i -> i, i
      | Range (i, j) -> i, j
    in
    let pos_cnum_start, pos_cnum_stop =
      match chars with
      | None -> 0, 0
      | Some (x, y) -> x, y
    in
    let pos = { Lexing.pos_fname; pos_lnum = 0; pos_bol = 0; pos_cnum = 0 } in
    let start = { pos with pos_lnum = pos_lnum_start; pos_cnum = pos_cnum_start } in
    let stop = { pos with pos_lnum = pos_lnum_stop; pos_cnum = pos_cnum_stop } in
    Stdune.Loc.create ~start ~stop
  ;;

  let parse_output ~dir s =
    Ocamlc_loc.parse s
    |> List.map ~f:(fun (report : Ocamlc_loc.report) ->
      let make_message (loc, message) =
        let loc = make_loc ~dir loc in
        let message = Pp.verbatim message in
        Stdune.User_message.make ~loc [ message ]
      in
      let main = make_message (report.loc, report.message) in
      let related = List.map report.related ~f:make_message in
      let severity : Diagnostic.severity =
        match report.severity with
        | Error _ -> Error
        | Warning _ -> Warning
        | Alert _ ->
          (* CR-someday ElectreAAS: parse alerts as alerts directly *)
          Warning
      in
      make_with_severity ~main ~related ~severity)
  ;;
end

module Build_outcome_with_diagnostics = struct
  type t =
    | Success
    | Failure of Compound_user_error.t list

  let sexp_v1 =
    let open Conv in
    let success = constr "Success" unit (fun () -> Success) in
    let failure = constr "Failure" unit (fun () -> Failure []) in
    let variants = [ econstr success; econstr failure ] in
    sum variants (function
      | Success -> case () success
      | Failure _ -> case () failure)
  ;;

  let sexp_v2 =
    let open Conv in
    let success = constr "Success" unit (fun () -> Success) in
    let failure =
      constr "Failure" (list Compound_user_error.sexp) (fun errors -> Failure errors)
    in
    let variants = [ econstr success; econstr failure ] in
    sum variants (function
      | Success -> case () success
      | Failure errors -> case errors failure)
  ;;

  let sexp = sexp_v2
end

module Files_to_promote = struct
  type t =
    | All
    | These of Stdune.Path.Source.t list

  let sexp_v1 =
    let open Conv in
    let to_ = function
      | [] -> All
      | paths -> These (List.map ~f:Stdune.Path.Source.of_string paths)
    in
    let from = function
      | All -> []
      | These paths -> List.map ~f:Stdune.Path.Source.to_string paths
    in
    iso (list Path.sexp) to_ from
  ;;

  let sexp_v2 =
    let open Conv in
    let all = constr "All" unit (fun () -> All) in
    let these =
      constr "These" (list Path.sexp) (fun paths ->
        These (List.map ~f:Stdune.Path.Source.of_string paths))
    in
    sum
      [ econstr all; econstr these ]
      (function
        | All -> case () all
        | These paths -> case (List.map ~f:Stdune.Path.Source.to_string paths) these)
  ;;

  let sexp = sexp_v2
end

module Promote_targets = struct
  module Matching = struct
    type t =
      | Exact
      | Prefix

    let sexp =
      let open Conv in
      enum [ "exact", Exact; "prefix", Prefix ]
    ;;
  end

  type t =
    { files : Files_to_promote.t
    ; matching : Matching.t
    }

  let make_sexp files_sexp =
    let open Conv in
    record
      (Record.make (fun files matching -> { files; matching })
       |> Record.field "files" (required files_sexp) ~get:(fun { files; _ } -> files)
       |> Record.field "matching" (required Matching.sexp) ~get:(fun { matching; _ } ->
         matching)
       |> Record.finish)
  ;;

  let sexp_v2 = make_sexp Files_to_promote.sexp_v1
  let sexp_v3 = make_sexp Files_to_promote.sexp_v2
  let sexp = sexp_v3
end

module Server_info = struct
  type watch_mode =
    [ `Eager
    | `Passive
    | `None
    ]

  let watch_mode_equal a b =
    match a, b with
    | `Eager, `Eager | `Passive, `Passive | `None, `None -> true
    | _, _ -> false
  ;;

  let watch_mode_sexp = Conv.enum [ "eager", `Eager; "passive", `Passive; "none", `None ]

  module Context = struct
    type t =
      { name : string
      ; profile : string
      }

    let name t = t.name
    let profile t = t.profile

    let equal { name = n1; profile = p1 } { name = n2; profile = p2 } =
      String.equal n1 n2 && String.equal p1 p2
    ;;

    let sexp =
      let open Conv in
      record
        (Record.make (fun name profile -> { name; profile })
         |> Record.field "name" (required string) ~get:name
         |> Record.field "profile" (required string) ~get:profile
         |> Record.finish)
    ;;
  end

  type t =
    { watch_mode : watch_mode
    ; concurrency : int
    ; auto_promote : bool
    ; stop_on_first_error : bool
    ; contexts : Context.t list
    ; clients : string list
    }

  let watch_mode t = t.watch_mode
  let concurrency t = t.concurrency
  let auto_promote t = t.auto_promote
  let stop_on_first_error t = t.stop_on_first_error
  let contexts t = t.contexts
  let clients t = t.clients

  let equal a b =
    watch_mode_equal a.watch_mode b.watch_mode
    && Int.equal a.concurrency b.concurrency
    && Stdune.Bool.equal a.auto_promote b.auto_promote
    && Stdune.Bool.equal a.stop_on_first_error b.stop_on_first_error
    && List.equal Context.equal a.contexts b.contexts
    && List.equal String.equal a.clients b.clients
  ;;

  let sexp =
    let open Conv in
    record
      (Record.make
         (fun watch_mode concurrency auto_promote stop_on_first_error contexts clients ->
            { watch_mode
            ; concurrency
            ; auto_promote
            ; stop_on_first_error
            ; contexts
            ; clients
            })
       |> Record.field "watch_mode" (required watch_mode_sexp) ~get:watch_mode
       |> Record.field "concurrency" (required int) ~get:concurrency
       |> Record.field "auto_promote" (required bool) ~get:auto_promote
       |> Record.field "stop_on_first_error" (required bool) ~get:stop_on_first_error
       |> Record.field "contexts" (required (list Context.sexp)) ~get:contexts
       |> Record.field "clients" (required (list string)) ~get:clients
       |> Record.finish)
  ;;
end

module Pending_promotion = struct
  type kind =
    [ `File
    | `Create_directory
    | `Delete
    ]

  type t =
    { source : string
    ; correction : string option
    ; kind : kind
    }

  let source t = t.source
  let correction t = t.correction
  let kind t = t.kind

  let kind_sexp =
    let open Conv in
    enum [ "file", `File; "create_directory", `Create_directory; "delete", `Delete ]
  ;;

  let sexp =
    let open Conv in
    record
      (Record.make (fun source correction kind -> { source; correction; kind })
       |> Record.field "source" (required string) ~get:source
       |> Record.field "correction" (optional string) ~get:correction
       |> Record.field "kind" (required kind_sexp) ~get:kind
       |> Record.finish)
  ;;

  let to_dyn t = Sexp.to_dyn (Conv.to_sexp sexp t)
end
