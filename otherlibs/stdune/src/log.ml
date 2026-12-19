let sprintf = Printf.sprintf

module Message = struct
  type level =
    [ `Warn
    | `Info
    | `Verbose
    ]

  let string_of_level = function
    | `Warn -> "Warn"
    | `Info -> "Info"
    | `Verbose -> "Verbose"
  ;;

  type t =
    { level : level
    ; message : string
    ; args : (string * Dyn.t) list
    }

  let ocamlparam () =
    { level = `Info
    ; message = "ocamlparam"
    ; args =
        [ ( "OCAMLPARAM"
          , Dyn.string
              (match Env.get Env.initial Env.Var._OCAMLPARAM with
               | Some s -> Printf.sprintf "%S" s
               | None -> "unset") )
        ]
    }
  ;;

  let create level message args = { level; message; args }
end

module File = struct
  type t =
    | Redirect of (Message.t -> unit)
    | No_log_file
    | Stderr
end

let t = Fdecl.create Dyn.opaque
let verbose = ref false

let format_args args =
  List.map args ~f:(fun (k, v) -> Printf.sprintf "%s: %s" k (Dyn.to_string v))
  |> String.concat ~sep:" "
;;

let write_oc oc { Message.level; message; args } =
  output_string
    oc
    (sprintf "%s %s | %s\n" (Message.string_of_level level) message (format_args args))
;;

let emit (t : File.t) (message : Message.t) =
  match t with
  | No_log_file -> ()
  | Redirect w -> w message
  | Stderr -> write_oc stderr message
;;

let init (dst : File.t) =
  Fdecl.set t dst;
  emit dst (Message.ocamlparam ())
;;

let t () = Fdecl.get t
let log f = emit (t ()) (f ())

let info message args =
  emit (t ()) { Message.level = `Info; message; args };
  if !verbose
  then (
    let formatted_args = format_args args in
    let full_msg =
      if String.is_empty formatted_args
      then message
      else sprintf "%s %s" message formatted_args
    in
    Console.print [ Pp.verbatim full_msg ])
;;

let warn message args = info ("Warning: " ^ message) args

let command ~command_line ~output ~exit_status =
  if !verbose
  then (
    let command_line = Lazy.force command_line in
    let command_line = Ansi_color.strip command_line in
    let exit_status =
      match (exit_status : Unix.process_status) with
      | WEXITED n -> Printf.sprintf "[%d]" n
      | WSIGNALED n ->
        let name = Signal.of_int n |> Signal.name in
        Printf.sprintf "[got signal %s]" name
      | WSTOPPED _ -> assert false
    in
    emit
      (t ())
      { Message.level = `Info
      ; message = "command"
      ; args =
          [ "command_line", Dyn.string command_line
          ; "outupt", Dyn.string output
          ; "exit_status", Dyn.string exit_status
          ]
      })
;;

let verbose_message m args = if !verbose then info m args
