open Import
open Fiber.O
open Action_types
module Action_output_limit = Execution_parameters.Action_output_limit

module Sandbox = struct
  type base = { landlock : Spawn.Landlock.t option Lazy.t }
  type t = { landlock : (Fd.t * Spawn.Landlock.t) option Lazy.t }

  let landlock_config = Config.make_toggle ~name:"landlock" ~default:`Enabled

  let landlock_enabled () =
    match Config.get landlock_config with
    | `Enabled -> Spawn.Landlock.available ()
    | `Disabled -> false
  ;;

  let open_directory path =
    Unix.openfile (Path.to_string path) [ O_RDONLY; O_CLOEXEC ] 0
    |> Fd.unsafe_of_unix_file_descr
  ;;

  let action_temp_dir = lazy (open_directory (Dtemp.action_temp_dir ()))
  let dev = lazy (open_directory (Path.of_string "/dev"))

  let create_base ~action_trace_root : base =
    let action_trace_root = lazy (open_directory action_trace_root) in
    let writable_directories = [ action_trace_root; action_temp_dir; dev ] in
    let landlock =
      lazy
        (if landlock_enabled ()
         then
           List.map writable_directories ~f:Lazy.force
           |> Spawn.Landlock.allow_writes_to_directories
           |> Option.some
         else None)
    in
    { landlock }
  ;;

  let for_action ({ landlock } : base) ~root : t =
    let landlock =
      lazy
        (match Lazy.force landlock with
         | None -> None
         | Some landlock ->
           let fd = open_directory root in
           (match Spawn.Landlock.add_writable_directories [ fd ] landlock with
            | landlock -> Some (fd, landlock)
            | exception exn ->
              let backtrace = Printexc.get_raw_backtrace () in
              Fd.close fd;
              Exn.raise_with_backtrace exn backtrace))
    in
    { landlock }
  ;;

  let to_landlock { landlock } = Option.map (Lazy.force landlock) ~f:snd

  let destroy { landlock } =
    if Lazy.is_val landlock
    then Option.iter (Lazy.force landlock) ~f:(fun (fd, _) -> Fd.close fd)
  ;;
end

let truncate_output source ~n =
  let length =
    match source with
    | `String contents -> Int64.of_int (String.length contents)
    | `Channel ic -> Stdlib.LargeFile.in_channel_length ic
  in
  let read pos length =
    match source with
    | `String contents ->
      String.sub contents ~pos:(Int64.to_int pos) ~len:(Int64.to_int length)
    | `Channel ic ->
      Stdlib.LargeFile.seek_in ic pos;
      really_input_string ic (Int64.to_int length)
  in
  if Int64.compare length (Int64.of_int n) <= 0
  then (
    match source with
    | `String contents -> contents
    | `Channel _ -> read 0L length)
  else (
    let rec index_from pos char =
      if Int64.compare pos length >= 0
      then None
      else (
        let count = Int64.min 4096L (Int64.sub length pos) in
        match String.index (read pos count) char with
        | None -> index_from (Int64.add pos count) char
        | Some index -> Some (Int64.add pos (Int64.of_int index)))
    in
    let rec rindex_from pos char =
      if Int64.compare pos 0L < 0
      then None
      else (
        let stop = Int64.succ pos in
        let start = Int64.max 0L (Int64.sub stop 4096L) in
        match String.rindex (read start (Int64.sub stop start)) char with
        | None -> rindex_from (Int64.pred start) char
        | Some index -> Some (Int64.add start (Int64.of_int index)))
    in
    let message = "...TRUNCATED BY DUNE..." in
    match
      let half = Int64.of_int (n / 2) in
      index_from half '\n', rindex_from (Int64.sub (Int64.pred length) half) '\n'
    with
    | Some first, Some last when Int64.compare first last < 0 ->
      String.concat
        ~sep:""
        [ read 0L (Int64.succ first); message; read last (Int64.sub length last) ]
    | _ ->
      let message = "\n" ^ message ^ "\n" in
      read 0L (Int64.of_int (max 0 (n - String.length message))) ^ message)
;;

let read_output path ~n =
  match Stdune.Io.read_file_if_small path ~max_size:n |> Result.ok_exn with
  | Some contents -> contents
  | None -> Stdune.Io.with_file_in path ~f:(fun ic -> truncate_output (`Channel ic) ~n)
;;

module Failure_mode = struct
  type ('a, 'b) t =
    | Strict : ('a, 'a) t
    | Accept : int Predicate.t -> ('a, ('a, int) result) t
    | Return : ('a, 'a * int) t
    | Timeout :
        { timeout : Time.Span.t option
        ; failure_mode : ('a, 'b) t
        }
        -> ('a, ('b, [ `Timed_out ]) result) t

  let rec accepted_codes : type a b. (a, b) t -> int -> bool = function
    | Strict -> Int.equal 0
    | Accept exit_codes -> fun i -> Predicate.test exit_codes i
    | Return -> fun _ -> true
    | Timeout { failure_mode; _ } -> accepted_codes failure_mode
  ;;

  let exit_code_of_result = function
    | `Finished n -> n
    | `Timeout -> Code_error.raise "should not return `Timeout" []
  ;;

  let timeout : type a b. (a, b) t -> Time.Span.t option = function
    | Timeout { timeout; _ } -> timeout
    | Strict | Accept _ | Return -> None
  ;;

  let rec map_result
    : type a b. (a, b) t -> [ `Timeout | `Finished of int ] -> f:(unit -> a) -> b
    =
    fun mode result ~f ->
    match mode with
    | Strict -> f ()
    | Accept _ ->
      (match exit_code_of_result result with
       | 0 -> Ok (f ())
       | n -> Error n)
    | Return -> f (), exit_code_of_result result
    | Timeout { failure_mode; _ } ->
      (match result with
       | `Timeout -> Error `Timed_out
       | `Finished _ -> Ok (map_result failure_mode result ~f))
  ;;
end

module Io = struct
  type input = Input
  type output = Output

  type 'a mode =
    | In : input mode
    | Out : output mode

  type kind =
    | File of
        { path : Path.t
        ; perm : Permissions.Mode.t
        }
    | Null
      (* This argument make no sense for inputs, but it seems annoying to
         change, especially as this code is meant to change again in #4435. *)
    | Terminal of
        { output_on_success : Action_output_on_success.t
        ; output_limit : Action_output_limit.t
        }
    | External

  type status =
    | Keep_open
    | Close_after_exec
    | Closed

  type 'a channel =
    | In_chan : in_channel -> input channel
    | Out_chan : out_channel -> output channel

  let descr_of_channel : type a. a channel -> Fd.t = function
    | In_chan ic -> Fd.unsafe_of_unix_file_descr (Unix.descr_of_in_channel ic)
    | Out_chan oc -> Fd.unsafe_of_unix_file_descr (Unix.descr_of_out_channel oc)
  ;;

  let channel_of_descr : type a. Fd.t -> a mode -> a channel =
    fun fd mode ->
    match mode with
    | In -> In_chan (Fd.to_in_channel fd)
    | Out -> Out_chan (Fd.to_out_channel fd)
  ;;

  let close_channel : type a. a channel -> unit = function
    | Out_chan ch -> Stdune.Io.close_out ch
    | In_chan ch -> close_in ch
  ;;

  type 'a t =
    { kind : kind
    ; fd : Fd.t Lazy.t
    ; channel : 'a channel Lazy.t
    ; mutable status : status
    }

  let terminal ch ~output_on_success ~output_limit =
    let fd = descr_of_channel ch in
    { kind = Terminal { output_on_success; output_limit }
    ; fd = lazy fd
    ; channel = lazy ch
    ; status = Keep_open
    }
  ;;

  let make_stdout = terminal (Out_chan stdout)

  let stdout =
    make_stdout ~output_on_success:Print ~output_limit:Action_output_limit.default
  ;;

  let make_stderr = terminal (Out_chan stderr)

  let stderr =
    make_stderr ~output_on_success:Print ~output_limit:Action_output_limit.default
  ;;

  let stdin =
    terminal
      (In_chan stdin)
      ~output_on_success:Print
      ~output_limit:Action_output_limit.default
  ;;

  let null (type a) (mode : a mode) : a t =
    let fd =
      lazy
        (match mode with
         | In -> Lazy.force Dev_null.in_
         | Out -> Lazy.force Dev_null.out)
    in
    let channel = lazy (channel_of_descr (Lazy.force fd) mode) in
    { kind = Null; fd; channel; status = Keep_open }
  ;;

  let file : type a. _ -> ?perm:Permissions.Mode.t -> a mode -> a t =
    fun fn ?(perm = Permissions.Mode.default_file) mode ->
    let fd =
      lazy
        (let flags =
           match mode with
           | Out -> [ Unix.O_WRONLY; O_CREAT; O_TRUNC ]
           | In -> [ O_RDONLY ]
         in
         Unix.openfile
           (Path.to_string fn)
           (O_CLOEXEC :: O_SHARE_DELETE :: flags)
           (Permissions.Mode.to_int perm)
         |> Fd.unsafe_of_unix_file_descr)
    in
    let channel = lazy (channel_of_descr (Lazy.force fd) mode) in
    { kind = File { path = fn; perm }; fd; channel; status = Close_after_exec }
  ;;

  let flush : type a. a t -> unit =
    fun t ->
    if Lazy.is_val t.channel
    then (
      match Lazy.force t.channel with
      | Out_chan oc -> flush oc
      | In_chan _ -> ())
  ;;

  let fd t =
    flush t;
    Lazy.force t.fd
  ;;

  let out_channel = function
    | { channel = (lazy (Out_chan oc)); _ } -> oc
  ;;

  let release t =
    match t.status with
    | Closed -> ()
    | Keep_open -> flush t
    | Close_after_exec ->
      t.status <- Closed;
      if Lazy.is_val t.channel
      then close_channel (Lazy.force t.channel)
      else Fd.close (Lazy.force t.fd)
  ;;

  let multi_use t = { t with status = Keep_open }

  let output_on_success (out : output t) =
    match out.kind with
    | Terminal { output_on_success; _ } -> output_on_success
    | _ -> Print
  ;;

  let output_limit (out : output t) =
    match out.kind with
    | Terminal { output_limit; _ } -> output_limit
    | _ -> Action_output_limit.default
  ;;

  let captured_stdout_policy t =
    if !Clflags.capture_outputs then output_on_success t else Print
  ;;

  let check_stdout ~loc contents =
    if not (String.is_empty contents)
    then
      User_error.raise
        ~loc
        [ Pp.text "Action produced unexpected output on stdout."; Pp.verbatim contents ]
  ;;

  let write_stdout t ~loc contents =
    match captured_stdout_policy t with
    | Print -> output_string (out_channel t) contents
    | Swallow -> ()
    | Must_be_empty ->
      check_stdout ~loc (truncate_output (`String contents) ~n:(output_limit t))
  ;;

  let cat t ~loc paths =
    let copy_files out =
      List.iter paths ~f:(fun path ->
        Stdune.Io.with_file_in path ~f:(fun input -> Stdune.Io.copy_channels input out))
    in
    match captured_stdout_policy t with
    | Print -> copy_files (out_channel t)
    | (Swallow | Must_be_empty) as policy ->
      let path = Temp.create File ~prefix:"dune" ~suffix:"stdout" in
      Exn.protect
        ~finally:(fun () -> Temp.destroy File path)
        ~f:(fun () ->
          match Stdune.Io.with_file_out path ~f:copy_files with
          | () ->
            (match policy with
             | Print | Swallow -> ()
             | Must_be_empty -> check_stdout ~loc (read_output path ~n:(output_limit t)))
          | exception exn ->
            let exn = Exn_with_backtrace.capture exn in
            output_string (out_channel t) (read_output path ~n:(output_limit t));
            flush t;
            Exn_with_backtrace.reraise exn)
  ;;
end

module Build = struct
  type rule_plugin =
    { initialized : unit Rpc.Server.Session.t option Fiber.Ivar.t
    ; exited : unit Fiber.Ivar.t
    }

  type t =
    { run_id : Run_id.t
    ; cancellation : Fiber.Cancel.t
    ; action_runner : Action_runner.t option
    ; mutable rule_plugins : rule_plugin list
    }

  let create ~action_runner ~run_id ~cancellation =
    { run_id; cancellation; action_runner; rule_plugins = [] }
  ;;

  let register_rule_plugin t ~initialized ~exited =
    t.rule_plugins <- { initialized; exited } :: t.rule_plugins
  ;;

  let complete_rule_plugins t =
    let plugins = t.rule_plugins in
    t.rule_plugins <- [];
    Fiber.parallel_iter plugins ~f:(fun { initialized; exited } ->
      let* session = Fiber.Ivar.read initialized in
      let* () =
        match session with
        | None -> Fiber.return ()
        | Some session -> Rpc.Server.Session.close session
      in
      Fiber.Ivar.read exited)
  ;;

  let run_id t = t.run_id
  let cancellation t = t.cancellation
  let action_runner t = t.action_runner
  let current : t option ref = ref None
  let get () = !current

  let with_ t f =
    let previous = !current in
    current := Some t;
    Fiber.finalize_now f ~finally:(fun () -> current := previous)
  ;;

  let cancel_current () =
    match !current with
    | None -> Fiber.return ()
    | Some { cancellation; _ } -> Fiber.Cancel.fire cancellation
  ;;
end

let io_to_redirection_path (kind : Io.kind) =
  match kind with
  | Terminal _ -> None
  | Null -> Some (Path.to_string Dev_null.path)
  | File { path; _ } -> Some (Path.to_string path)
  | External -> None
;;

let command_line_enclosers
      ~dir
      ~(stdout_to : Io.output Io.t)
      ~(stderr_to : Io.output Io.t)
      ~(stdin_from : Io.input Io.t)
  =
  let quote fn = String.quote_for_shell (Path.to_string fn) in
  let prefix, suffix =
    match dir with
    | None -> "", ""
    | Some dir -> sprintf "(cd %s && " (quote dir), ")"
  in
  let suffix =
    match stdin_from.kind with
    | Null | Terminal _ | External -> suffix
    | File { path; _ } -> suffix ^ " < " ^ quote path
  in
  let suffix =
    match
      io_to_redirection_path stdout_to.kind, io_to_redirection_path stderr_to.kind
    with
    | Some fn1, Some fn2 when String.equal fn1 fn2 ->
      suffix ^ " &> " ^ String.quote_for_shell fn1
    | path_out, path_err ->
      let add_to_suffix suffix path redirect =
        match path with
        | None -> suffix
        | Some path -> suffix ^ redirect ^ String.quote_for_shell path
      in
      let suffix = add_to_suffix suffix path_out " > " in
      add_to_suffix suffix path_err " 2> "
  in
  prefix, suffix
;;

let command_line ~prog ~args ~dir ~stdout_to ~stderr_to ~stdin_from =
  let prefix, suffix = command_line_enclosers ~dir ~stdout_to ~stderr_to ~stdin_from in
  prefix ^ String.quote_list_for_shell (prog :: args) ^ suffix
;;

module Fancy = struct
  let split_prog s =
    let len = String.length s in
    if len = 0
    then "", "", ""
    else (
      let rec find_prog_start i =
        if i < 0
        then 0
        else (
          match s.[i] with
          | '\\' | '/' -> i + 1
          | _ -> find_prog_start (i - 1))
      in
      let prog_end =
        match s.[len - 1] with
        | '"' -> len - 1
        | _ -> len
      in
      let prog_start = find_prog_start (prog_end - 1) in
      let prog_end =
        match String.index_from s prog_start '.' with
        | None -> prog_end
        | Some i -> i
      in
      let before = String.take s prog_start in
      let after = String.drop s prog_end in
      let prog = String.sub s ~pos:prog_start ~len:(prog_end - prog_start) in
      before, prog, after)
  ;;

  let short_prog_name_of_prog s =
    let _, s, _ = split_prog s in
    s
  ;;

  let color_combos =
    [| [ `Fg_blue; `Bg_bright_green ]
     ; [ `Fg_red; `Bg_bright_yellow ]
     ; [ `Fg_yellow; `Bg_blue ]
     ; [ `Fg_magenta; `Bg_bright_cyan ]
     ; [ `Fg_bright_green; `Bg_blue ]
     ; [ `Fg_bright_yellow; `Bg_red ]
     ; [ `Fg_blue; `Bg_yellow ]
     ; [ `Fg_bright_cyan; `Bg_magenta ]
    |]
  ;;

  let colorize_prog s =
    let len = String.length s in
    if len = 0
    then Pp.verbatim s
    else (
      let before, prog, after = split_prog s in
      let styles =
        let hash = Poly.hash prog in
        let styles = color_combos.(hash mod Array.length color_combos) in
        User_message.Style.Ansi_styles styles
      in
      Pp.seq
        (Pp.verbatim before)
        (Pp.seq (Pp.tag styles (Pp.verbatim prog)) (Pp.verbatim after)))
  ;;

  let rec colorize_args = function
    | [] -> []
    | "-o" :: fn :: rest ->
      Pp.verbatim "-o"
      :: Pp.tag
           (User_message.Style.Ansi_styles [ `Bold; `Fg_green ])
           (Pp.verbatim (String.quote_for_shell fn))
      :: colorize_args rest
    | x :: rest -> Pp.verbatim (String.quote_for_shell x) :: colorize_args rest
  ;;

  let command_line ~prog ~args ~dir ~stdout_to ~stderr_to ~stdin_from =
    let open Pp.O in
    let prog = colorize_prog (String.quote_for_shell prog) in
    let pp = Pp.concat ~sep:(Pp.char ' ') (prog :: colorize_args args) in
    let prefix, suffix = command_line_enclosers ~dir ~stdout_to ~stderr_to ~stdin_from in
    Pp.verbatim prefix ++ pp ++ Pp.verbatim suffix
  ;;
end

module Exit_status = Dune_trace.Event.Exit_status

(* Implemt the rendering for [--display short] *)
module Short_display = struct
  let pp_purpose = function
    | Process_metadata.Internal_job -> Pp.verbatim "(internal)"
    | Process_metadata.Build_job targets ->
      let rec split_paths targets_acc ctxs_acc = function
        | [] -> List.rev targets_acc, Context_name.Set.to_list ctxs_acc
        | path :: rest ->
          let add_ctx ctx acc =
            if Context_name.is_default ctx then acc else Context_name.Set.add acc ctx
          in
          (match Dpath.analyse_target path with
           | Other path ->
             split_paths (Path.Build.to_string path :: targets_acc) ctxs_acc rest
           | Regular (ctx, filename) ->
             split_paths
               (Path.Source.to_string filename :: targets_acc)
               (add_ctx ctx ctxs_acc)
               rest
           | Alias (ctx, name) ->
             split_paths
               (("alias " ^ Path.Source.to_string name) :: targets_acc)
               (add_ctx ctx ctxs_acc)
               rest
           | Anonymous_action ctx ->
             split_paths ("(anonymous)" :: targets_acc) (add_ctx ctx ctxs_acc) rest)
      in
      let target_names, contexts =
        let targets =
          match targets with
          | None -> []
          | Some targets ->
            Targets.Validated.fold
              targets
              ~init:[]
              ~file:(fun path acc -> path :: acc)
              ~dir:(fun dir acc -> dir :: acc)
            |> List.rev
        in
        split_paths [] Context_name.Set.empty targets
      in
      let targets =
        List.map target_names ~f:(fun fn ->
          match Stdlib.Filename.extension fn with
          | "" -> fn, ""
          | s -> String.split_n fn (String.length fn - String.length s + 1))
        |> String.Map.of_list_multi
        |> String.Map.to_list_map ~f:(fun prefix suffixes ->
          match suffixes with
          | [] -> assert false
          | [ suffix ] -> prefix ^ suffix
          | _ -> sprintf "%s{%s}" prefix (String.concat ~sep:"," suffixes))
        |> String.concat ~sep:","
      in
      let pp = Pp.verbatim targets in
      (match contexts with
       | [] -> pp
       | l ->
         let open Pp.O in
         pp
         ++ Pp.char ' '
         ++ Pp.tag
              User_message.Style.Details
              (Pp.char '['
               ++ Pp.concat_map l ~sep:(Pp.char ',') ~f:(fun ctx ->
                 Pp.verbatim (Context_name.to_string ctx))
               ++ Pp.char ']'))
  ;;

  let progname_and_purpose ~tag ~prog ~purpose =
    User_message.aligned_message
      ~left:(tag, Fancy.short_prog_name_of_prog prog)
      ~right:(pp_purpose purpose)
  ;;

  let pp_ok = progname_and_purpose ~tag:Ok

  let pp_error
        ~prog
        ~purpose
        ~has_unexpected_stdout
        ~has_unexpected_stderr
        ~(error : Exit_status.error)
    =
    let open Pp.O in
    let msg =
      match error with
      | Signaled signame -> sprintf "(got signal %s)" (Signal.name signame)
      | Failed n ->
        let unexpected_outputs =
          List.filter_map
            [ has_unexpected_stdout, "stdout"; has_unexpected_stderr, "stderr" ]
            ~f:(fun (b, name) -> Option.some_if b name)
        in
        (match n, unexpected_outputs with
         | 0, _ :: _ ->
           sprintf
             "(had unexpected output on %s)"
             (String.enumerate_and unexpected_outputs)
         | _ -> sprintf "(exit %d)" n)
    in
    progname_and_purpose ~prog ~tag:Error ~purpose
    ++ Pp.char ' '
    ++ Pp.tag User_message.Style.Error (Pp.verbatim msg)
  ;;
end

let cmdline_approximate_length prog args =
  Array.Immutable.fold_left args ~init:(String.length prog) ~f:(fun acc arg ->
    acc + String.length arg)
;;

let pp_id id =
  let open Pp.O in
  Pp.char '['
  ++ Pp.tag User_message.Style.Id (Pp.textf "%d" (Running_jobs.Id.to_int id))
  ++ Pp.char ']'
;;

module Handle_exit_status = struct
  open Exit_status

  type output =
    | No_output
    | Has_output of
        { with_color : User_message.Style.t Pp.t
        ; without_color : string
        ; has_embedded_location : bool
        }

  let pp_output = function
    | No_output -> []
    | Has_output t -> [ t.with_color ]
  ;;

  let parse_output = function
    | "" -> No_output
    | s ->
      let with_color =
        Pp.map_tags (Ansi_color.parse s) ~f:(fun styles ->
          User_message.Style.Ansi_styles styles)
      in
      let without_color = Ansi_color.strip s in
      let has_embedded_location = String.starts_with ~prefix:"File " without_color in
      Has_output { with_color; without_color; has_embedded_location }
  ;;

  let get_loc_compound_and_dir ~dir ~metadata ~output =
    let loc = metadata.Process_metadata.loc in
    let compound = metadata.Process_metadata.compound in
    let promotion = metadata.Process_metadata.promotion in
    let dir = Option.value dir ~default:Path.root in
    let compound, has_embedded_location =
      match output with
      | No_output -> compound, false
      | Has_output output ->
        if output.has_embedded_location
        then (
          match Compound_user_error.parse_output ~dir output.without_color with
          | [] -> compound, true
          | errors -> errors, true)
        else compound, false
    in
    loc, compound, has_embedded_location, dir, promotion
  ;;

  let fail ?dir ~loc ~compound ~has_embedded_location ?promotion paragraphs =
    (* We don't use [User_error.make] as it would add the "Error: " prefix. We
       don't need this prefix as it is already included in the output of the
       command. *)
    let dir = Option.map ~f:Path.to_string dir in
    raise
      (User_error.E
         (User_message.make
            ?dir
            ?loc
            ~compound
            ~has_embedded_location
            ?promotion
            paragraphs))
  ;;

  let verbose t ~id ~metadata ~output ~command_line ~dir =
    let open Pp.O in
    let output = parse_output output in
    match t with
    | Ok n ->
      (match output with
       | No_output -> ()
       | Has_output output ->
         Console.print_user_message
           (User_message.make
              [ Pp.tag User_message.Style.Kwd (Pp.verbatim "Output")
                ++ pp_id id
                ++ Pp.char ':'
              ; output.with_color
              ]));
      n
    | Error err ->
      let msg =
        match err with
        | Failed n -> sprintf "exited with code %d" n
        | Signaled signame -> sprintf "got signal %s" (Signal.name signame)
      in
      let loc, compound, has_embedded_location, dir, promotion =
        get_loc_compound_and_dir ~dir ~metadata ~output
      in
      fail
        ~dir
        ~has_embedded_location
        ~loc
        ~compound
        ?promotion
        ((Pp.tag User_message.Style.Kwd (Pp.verbatim "Command")
          ++ Pp.space
          ++ pp_id id
          ++ Pp.space
          ++ Pp.text msg
          ++ Pp.char ':')
         :: (Pp.tag User_message.Style.Prompt (Pp.char '$') ++ Pp.char ' ' ++ command_line)
         :: pp_output output)
  ;;

  let non_verbose
        t
        ~(verbosity : Display.t)
        ~metadata
        ~output
        ~prog
        ~command_line
        ~dir
        ~has_unexpected_stdout
        ~has_unexpected_stderr
    =
    let output = parse_output output in
    let show_command =
      !Clflags.always_show_command_line
      ||
      (* We want to show command lines in the CI, but not when running inside
            dune. Otherwise tests would yield different result whether they are
            executed locally or in the CI. *)
      (Execution_env.inside_ci && not Execution_env.inside_dune)
    in
    let add_command_line paragraphs =
      if show_command
      then
        Pp.tag User_message.Style.Details (Pp.verbatim (Lazy.force command_line))
        :: paragraphs
      else paragraphs
    in
    let purpose = metadata.Process_metadata.purpose in
    match t with
    | Ok n ->
      let paragraphs =
        match output with
        | No_output -> []
        | Has_output output -> add_command_line [ output.with_color ]
      in
      let paragraphs =
        match verbosity, purpose, output with
        | Short, Process_metadata.Build_job _, _
        | Short, Process_metadata.Internal_job, Has_output _ ->
          Short_display.pp_ok ~prog ~purpose :: paragraphs
        | _ -> paragraphs
      in
      if not (List.is_empty paragraphs)
      then Console.print_user_message (User_message.make paragraphs);
      n
    | Error error ->
      let loc, compound, has_embedded_location, dir, promotion =
        get_loc_compound_and_dir ~dir ~metadata ~output
      in
      let paragraphs =
        match verbosity with
        | Short ->
          Short_display.pp_error
            ~prog
            ~purpose
            ~error
            ~has_unexpected_stdout
            ~has_unexpected_stderr
          :: add_command_line (pp_output output)
        | _ ->
          add_command_line
            (match error, output with
             | Failed _, Has_output output -> [ output.with_color ]
             | Signaled signame, _ ->
               Pp.textf "Command got signal %s." (Signal.name signame) :: pp_output output
             | Failed exitcode, No_output ->
               (* If the command has no output, we need to say something.
                  Otherwise it's not clear what's going on. *)
               (* When debugging segfaults, 0xc0000005 is a slightly easier
                  random number to pattern match and 🤦 than -1073741819! *)
               let exitcode =
                 if Sys.win32 && exitcode < 0
                 then Printf.sprintf "0x%08lx" (Int32.of_int exitcode)
                 else string_of_int exitcode
               in
               [ Pp.textf "Command exited with code %s." exitcode ])
      in
      fail ~dir ~loc ~compound ~has_embedded_location ?promotion paragraphs
  ;;
end

type t =
  { started_at : Time.t
  ; pid : Pid.t
  ; is_process_group_leader : bool
  ; response_file : Path.t option
  ; stdout : Path.t option
  ; stderr : Path.t option
  ; stdout_on_success : Action_output_on_success.t
  ; stderr_on_success : Action_output_on_success.t
  ; stdout_limit : Action_output_limit.t
  ; stderr_limit : Action_output_limit.t
  }

module Result = struct
  type nonrec process = t

  module Out = struct
    type state =
      | No_capture
      | File of Path.t
      | Read of string
      | Closed

    type t =
      { on_success : Action_output_on_success.t
      ; limit : Action_output_limit.t
      ; mutable unexpected_output : bool
      ; mutable state : state
      }

    let get t =
      match t.state with
      | Closed ->
        Code_error.raise "it is an error to access the contents after it's closed" []
      | No_capture -> ""
      | Read s -> s
      | File p ->
        let contents = read_output p ~n:t.limit in
        Temp.destroy File p;
        t.state <- Read contents;
        contents
    ;;

    let cleanup_file t =
      match t.state with
      | File p -> Temp.destroy File p
      | _ -> ()
    ;;

    let close t =
      cleanup_file t;
      t.state <- Closed
    ;;

    let make f ~on_success ~limit =
      let state =
        match f with
        | None -> No_capture
        | Some p -> File p
      in
      { state; on_success; limit; unexpected_output = false }
    ;;

    let%expect_test "captured output truncation" =
      let path = Temp.create File ~prefix:"dune" ~suffix:"output" in
      Exn.protect
        ~finally:(fun () -> Temp.destroy File path)
        ~f:(fun () ->
          let read contents n =
            Stdune.Io.write_file_exn path contents;
            get (make (Some path) ~on_success:Print ~limit:n)
          in
          Printf.printf "empty: %S\n" (read "" 0);
          Printf.printf "under limit: %S\n" (read "short\n" 100);
          Printf.printf "at limit: %S\n" (read "short\n" 6);
          Printf.printf "over limit: %S\n" (read "short\n" 5);
          Printf.printf "zero limit: %S\n" (read "short\n" 0);
          Printf.printf "single line: %S\n" (read (String.make 100 'x') 30);
          let lines =
            List.init 100 ~f:(fun i -> sprintf "%02d\n" i) |> String.concat ~sep:""
          in
          Printf.printf "lines:\n%s" (read lines 40);
          Printf.printf
            "long lines: %S\n"
            (read (String.make 100 'x' ^ "\n" ^ String.make 100 'y') 30);
          let overlapping =
            List.init 20 ~f:(fun i -> sprintf "%02d\n" i) |> String.concat ~sep:""
          in
          Printf.printf "overlapping windows:\n%s" (read overlapping 40);
          [%expect
            {|
            empty: ""
            under limit: "short\n"
            at limit: "short\n"
            over limit: "\n...TRUNCATED BY DUNE...\n"
            zero limit: "\n...TRUNCATED BY DUNE...\n"
            single line: "xxxxx\n...TRUNCATED BY DUNE...\n"
            lines:
            00
            01
            02
            03
            04
            05
            06
            ...TRUNCATED BY DUNE...
            93
            94
            95
            96
            97
            98
            99
            long lines: "xxxxx\n...TRUNCATED BY DUNE...\n"
            overlapping windows:
            00
            01
            02
            03
            04
            05
            06
            ...TRUNCATED BY DUNE...
            13
            14
            15
            16
            17
            18
            19
            |}])
    ;;

    let%expect_test "truncation with long lines around the cut points" =
      let path = Temp.create File ~prefix:"dune" ~suffix:"output" in
      Exn.protect
        ~finally:(fun () -> Temp.destroy File path)
        ~f:(fun () ->
          let contents =
            "header\n"
            ^ String.make 40 'x'
            ^ "\nmiddle\n"
            ^ String.make 40 'y'
            ^ "\ntail\n"
          in
          Stdune.Io.write_file_exn path contents;
          print_string (get (make (Some path) ~on_success:Print ~limit:30));
          [%expect
            {|
            header
            xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx
            ...TRUNCATED BY DUNE...
            yyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyy
            tail
            |}])
    ;;

    let check_unexpected_output_and_swallow_on_success t =
      (match t.state with
       | Closed -> Code_error.raise "already closed" []
       | _ -> ());
      match t.on_success with
      | Must_be_empty -> t.unexpected_output <- get t <> ""
      | Swallow ->
        cleanup_file t;
        t.state <- No_capture
      | Print -> ()
    ;;
  end

  type t =
    { stdout : Out.t
    ; stderr : Out.t
    ; exit_status : Exit_status.t
    }

  let close t =
    Out.close t.stdout;
    Out.close t.stderr
  ;;

  let make
        ({ stdout_on_success
         ; stderr_on_success
         ; stdout_limit
         ; stderr_limit
         ; stdout
         ; stderr
         ; _
         } :
          process)
        (process_info : Proc.Process_info.t)
        fail_mode
    =
    let stdout = Out.make stdout ~on_success:stdout_on_success ~limit:stdout_limit in
    let stderr = Out.make stderr ~on_success:stderr_on_success ~limit:stderr_limit in
    let exit_status : Exit_status.t =
      match process_info.status with
      | WEXITED n when Failure_mode.accepted_codes fail_mode n ->
        Out.check_unexpected_output_and_swallow_on_success stdout;
        Out.check_unexpected_output_and_swallow_on_success stderr;
        if stdout.unexpected_output || stderr.unexpected_output
        then Error (Failed n)
        else Ok n
      | WEXITED n -> Error (Failed n)
      | WSIGNALED n -> Error (Signaled (Signal.of_int n))
      | WSTOPPED _ -> assert false
    in
    { stdout; stderr; exit_status }
  ;;
end

let targets_of_purpose (purpose : Process_metadata.purpose) =
  match purpose with
  | Process_metadata.Internal_job -> None
  | Build_job None -> None
  | Build_job (Some { dirs; files; root }) -> Some { Dune_trace.Event.root; dirs; files }
;;

let target_strings_of_purpose (purpose : Process_metadata.purpose) =
  match purpose with
  | Process_metadata.Internal_job | Build_job None -> []
  | Build_job (Some targets) ->
    Targets.Validated.fold
      targets
      ~init:[]
      ~file:(fun path acc -> Path.Build.to_string path :: acc)
      ~dir:(fun path acc -> Path.Build.to_string path :: acc)
    |> List.rev
;;

let exit_code_of_status (status : Unix.process_status) =
  match status with
  | WEXITED n -> Some n
  | WSIGNALED _ | WSTOPPED _ -> None
;;

let report_process_finished
      ?(extra_args = [])
      ~metadata
      ~dir
      ~prog
      ~pid
      ~args
      ~started_at
      ~exit_status
      ~stdout
      ~stderr
      (times : Proc.Times.t)
  =
  Dune_trace.emit Process (fun () ->
    let stdout = Result.Out.get stdout in
    let stderr = Result.Out.get stderr in
    Dune_trace.Event.process
      ~extra_args
      ~name:metadata.Process_metadata.name
      ~started_at
      ~targets:(targets_of_purpose metadata.purpose)
      ~categories:metadata.Process_metadata.categories
      ~pid
      ~exit:exit_status
      ~prog
      ~process_args:args
      ~dir
      ~stdout
      ~stderr
      ~(times : Proc.Times.t))
;;

type prepared_outputs =
  { stdout_on_success : Action_output_on_success.t
  ; stderr_on_success : Action_output_on_success.t
  ; stdout_limit : Action_output_limit.t
  ; stderr_limit : Action_output_limit.t
  ; stdout_capture : Path.t option
  ; stderr_capture : Path.t option
  ; stdout : Io.output Io.t
  ; stderr : Io.output Io.t
  }

let prepare_outputs ~(stdout : _ Io.t) ~(stderr : _ Io.t) =
  let stdout_on_success = Io.output_on_success stdout
  and stderr_on_success = Io.output_on_success stderr in
  let stdout_limit = Io.output_limit stdout
  and stderr_limit = Io.output_limit stderr in
  let (stdout_capture, stdout), (stderr_capture, stderr) =
    match stdout.kind, stderr.kind with
    | External, _ | _, External -> (None, stdout), (None, stderr)
    | (Terminal _, _ | _, Terminal _) when !Clflags.capture_outputs ->
      let capture ~suffix =
        let fn = Temp.create File ~prefix:"dune" ~suffix in
        Some fn, Io.file fn Io.Out
      in
      let stdout_capture, stdout =
        match stdout.kind with
        | Terminal _ ->
          Io.flush stdout;
          capture ~suffix:"stdout"
        | _ -> None, stdout
      in
      let stderr =
        match stdout.kind, stderr.kind with
        | ( Terminal { output_on_success = Print; _ }
          , Terminal { output_on_success = Print; _ } )
        | ( Terminal { output_on_success = Swallow; _ }
          , Terminal { output_on_success = Swallow; _ } ) ->
          (* We don't merge when both are [Must_be_empty]. If we did and an
             action had unexpected output on both stdout and stderr the
             error message would be "has unexpected output on stdout". With
             the current code, it is "has unexpected output on stdout and
             stderr", which is more precise. *)
          Io.flush stderr;
          None, stdout
        | _, Terminal _ ->
          Io.flush stderr;
          capture ~suffix:"stderr"
        | _ -> None, stderr
      in
      (stdout_capture, stdout), stderr
    | _ -> (None, stdout), (None, stderr)
  in
  { stdout_on_success
  ; stderr_on_success
  ; stdout_limit
  ; stderr_limit
  ; stdout_capture
  ; stderr_capture
  ; stdout
  ; stderr
  }
;;

let await ?cancellation ~timeout { response_file; pid; is_process_group_leader; _ } =
  let+ process_info, termination_reason =
    Scheduler.wait_for_build_process ?cancellation ?timeout pid ~is_process_group_leader
  in
  Option.iter response_file ~f:(fun path -> path |> Path.to_string |> Fpath.unlink_exn);
  process_info, termination_reason
;;

let actions_nice =
  Config.make
    ~name:"actions_nice"
    ~of_string:(function
      | "none" -> Ok None
      | value ->
        (match Option.bind (Int.of_string value) ~f:Spawn.Nice.of_int with
         | Some nice -> Ok (Some nice)
         | None -> Error "expected \"none\" or an integer between 0 and 19"))
    ~default:(Spawn.Nice.of_int 5)
;;

let spawn
      ?dir
      ?(env = Env.initial)
      ?(emit_trace = true)
      ~(prepared_outputs : prepared_outputs)
      ~(stdin : _ Io.t)
      ~queued
      ~setpgid
      ~prog
      ~args
      ~metadata
      ~timeout
      ~sandbox
      ()
  =
  let { stdout_on_success
      ; stderr_on_success
      ; stdout_limit
      ; stderr_limit
      ; stdout_capture
      ; stderr_capture
      ; stdout
      ; stderr
      }
    =
    prepared_outputs
  in
  let prog_str = Path.reach_for_running ?from:dir prog in
  (* Normalise to backslashes on Windows. Dune's path representation uses '/'
     across platforms for consistency, but some Windows programs (notably
     cmd.exe, which scans argv[0] for '/c') misparse mixed separators.
     Backslashes are the native form on Windows, so we normalise here at the
     boundary between Dune's path representation and the OS. *)
  let prog_str =
    if Sys.win32 then String.replace_char prog_str ~from:'/' ~to_:'\\' else prog_str
  in
  let args, response_file =
    if Sys.win32 && cmdline_approximate_length prog_str args >= 1024
    then (
      match Response_file.get ~prog with
      | Not_supported -> args, None
      | Zero_terminated_strings arg ->
        let fn = Temp.create File ~prefix:"responsefile" ~suffix:"data" in
        Stdune.Io.with_file_out fn ~f:(fun oc ->
          Array.Immutable.iter args ~f:(fun arg ->
            output_string oc arg;
            output_char oc '\000'));
        Array.Immutable.of_list [ arg; Path.to_string fn ], Some fn)
    else args, None
  in
  let started_at =
    (* jeremiedimino: I think we should do this just before the [execve]
       in the stub for [Spawn.spawn] to be as precise as possible *)
    Time.now ()
  in
  let pid =
    let stdout = Io.fd stdout in
    let stderr = Io.fd stderr in
    let stdin = Io.fd stdin in
    let cwd =
      match dir with
      | None -> Spawn.Working_dir.inherit_
      | Some dir -> Spawn.Working_dir.path (Path.to_string dir)
    in
    let landlock = Option.bind sandbox ~f:Sandbox.to_landlock in
    let { Process_metadata.purpose; _ } = metadata in
    let nice =
      match purpose with
      | Internal_job -> None
      | Build_job _ -> Config.get actions_nice
    in
    Spawn.spawn
      ()
      ~nice
      ~prog:prog_str
      ~argv0:prog_str
      ~args
      ~env
      ~stdout
      ~stderr
      ~stdin
      ?setpgid
      ?landlock
      ~cwd
  in
  if emit_trace
  then
    Dune_trace.emit Process (fun () ->
      Dune_trace.Event.process_start
        ~extra_args:[]
        ~targets:(targets_of_purpose metadata.purpose)
        ~pid
        ~dir
        ~prog:prog_str
        ~args
        ~timeout
        ~name:metadata.Process_metadata.name
        ~categories:metadata.Process_metadata.categories
        ~started_at
        ~queued
        ~job_slots:metadata.job_slots);
  Io.release stdout;
  Io.release stderr;
  { started_at
  ; pid
  ; is_process_group_leader = Option.is_some setpgid
  ; response_file
  ; stdout = stdout_capture
  ; stderr = stderr_capture
  ; stdout_on_success
  ; stderr_on_success
  ; stdout_limit
  ; stderr_limit
  }
;;

let runner_stdio (io : _ Io.t) : Process_runner.stdio option =
  match io.kind with
  | Null -> Some Null
  | Terminal _ -> Some Terminal
  | File { path; perm } -> Some (File { path; perm })
  | External -> None
;;

let runner_request
      ~dir
      ~env
      ~metadata
      ~prog
      ~args
      ~(stdin_from : Io.input Io.t)
      ~(stdout_to : Io.output Io.t)
      ~(stderr_to : Io.output Io.t)
      ~setpgid
      ~timeout
      ~queued
  =
  if not metadata.Process_metadata.can_run_in_action_runner
  then None
  else (
    let same_output = Stdlib.( == ) stdout_to stderr_to in
    match runner_stdio stdin_from, runner_stdio stdout_to with
    | Some stdin_from, Some stdout_to ->
      let stderr_to =
        if same_output
        then Some Process_runner.Stderr.Same_as_stdout
        else (
          match runner_stdio stderr_to with
          | None -> None
          | Some stderr_to -> Some (Process_runner.Stderr.Output stderr_to))
      in
      (match stderr_to with
       | None -> None
       | Some stderr_to ->
         Some
           { Process_runner.dir
           ; env
           ; metadata
           ; prog
           ; args
           ; stdin_from
           ; stdout_to
           ; stderr_to
           ; create_process_group = Option.is_some setpgid
           ; timeout
           ; queued
           })
    | None, _ | _, None -> None)
;;

let exec_locally
      ~build
      ({ Process_runner.dir
       ; env
       ; metadata
       ; prog
       ; args
       ; stdin_from
       ; stdout_to
       ; stderr_to
       ; create_process_group
       ; timeout
       ; queued
       } :
        Process_runner.request)
  =
  let stdin =
    match stdin_from with
    | Null -> Io.null Io.In
    | Terminal -> Io.stdin
    | File { path; _ } -> Io.file path Io.In
  in
  let output (stdio : Process_runner.stdio) terminal =
    match stdio with
    | Null -> Io.null Io.Out
    | Terminal -> terminal
    | File { path; perm } -> Io.file path Io.Out ~perm
  in
  let stdout = output stdout_to Io.stdout in
  let stderr =
    match stderr_to with
    | Same_as_stdout -> stdout
    | Output stdio -> output stdio Io.stderr
  in
  let prepared_outputs =
    { stdout_on_success = Io.output_on_success stdout
    ; stderr_on_success = Io.output_on_success stderr
    ; stdout_limit = Io.output_limit stdout
    ; stderr_limit = Io.output_limit stderr
    ; stdout_capture = None
    ; stderr_capture = None
    ; stdout
    ; stderr
    }
  in
  Fiber.finalize_now
    (fun () ->
       let t =
         spawn
           ?dir
           ~env
           ~emit_trace:false
           ~prepared_outputs
           ~stdin
           ~queued
           ~setpgid:
             (if create_process_group then Some Spawn.Pgid.new_process_group else None)
           ~prog
           ~args
           ~metadata
           ~timeout
           ~sandbox:None
           ()
       in
       let { Build.cancellation; _ } = build in
       let+ process_info, termination_reason = await ~cancellation ~timeout t in
       let times =
         { Proc.Times.elapsed_time = Time.diff process_info.end_time t.started_at
         ; resource_usage = process_info.resource_usage
         }
       in
       { Process_runner.started_at = t.started_at
       ; process_info
       ; termination_reason
       ; times
       ; trace_args = []
       })
    ~finally:(fun () -> Io.release stdin)
;;

let run_internal
      ~job_slot
      ?dir
      ~(display : Display.t)
      ?(stdout_to = Io.stdout)
      ?(stderr_to = Io.stderr)
      ?(stdin_from = Io.null In)
      ?env
      ?(metadata = Process_metadata.default)
      ?(setpgid = Some Spawn.Pgid.new_process_group)
      ?build
      ?sandbox
      fail_mode
      prog
      args
  =
  let start = Time.now () in
  let build =
    match build with
    | Some _ -> build
    | None -> Build.get ()
  in
  let cancellation =
    Option.map build ~f:(fun { Build.cancellation; _ } -> cancellation)
  in
  let with_job_slot =
    match job_slot, cancellation with
    | None, _ -> Scheduler.with_job_slot ?cancellation ~job_slots:metadata.job_slots
    | Some slot, Some cancellation -> Scheduler.Job_slot.run slot cancellation
    | Some _, None -> Code_error.raise "Dynamic action outside a build" []
  in
  with_job_slot (fun () ->
    let queued = Time.diff (Time.now ()) start in
    let dir =
      match dir with
      | None -> dir
      | Some p -> if Path.is_root p then None else Some p
    in
    let id = Running_jobs.Id.gen () in
    let prog_str = Path.reach_for_running ?from:dir prog in
    let command_line =
      lazy
        (command_line
           ~prog:prog_str
           ~args:(Array.Immutable.to_list args)
           ~dir
           ~stdout_to
           ~stderr_to
           ~stdin_from)
    in
    let fancy_command_line =
      match display with
      | Verbose ->
        let open Pp.O in
        let cmdline =
          Fancy.command_line
            ~prog:prog_str
            ~args:(Array.Immutable.to_list args)
            ~dir
            ~stdout_to
            ~stderr_to
            ~stdin_from
        in
        Console.print_user_message
          (User_message.make
             [ Pp.tag User_message.Style.Kwd (Pp.verbatim "Running")
               ++ pp_id id
               ++ Pp.verbatim ": "
               ++ cmdline
             ]);
        cmdline
      | _ -> Pp.nop
    in
    let timeout = Failure_mode.timeout fail_mode in
    let prepared_outputs = prepare_outputs ~stdout:stdout_to ~stderr:stderr_to in
    let env = Option.value env ~default:Env.initial in
    let env =
      let { Process_metadata.purpose; _ } = metadata in
      match purpose with
      | Internal_job -> Dtemp.add_to_env env ~purpose
      | Build_job _ -> env
    in
    let description =
      match metadata.Process_metadata.purpose with
      | Process_metadata.Internal_job -> Pp.text "(internal)"
      | Process_metadata.Build_job None -> Pp.text "(no targets)"
      | Process_metadata.Build_job (Some target) ->
        Targets.Validated.head target |> Path.Build.to_string_maybe_quoted |> Pp.verbatim
    in
    let args_list = Array.Immutable.to_list args in
    let dir_str = Option.map dir ~f:Path.to_string in
    let targets = target_strings_of_purpose metadata.purpose in
    let start_running_job pid ~started_at =
      Running_jobs.start
        id
        pid
        ~description
        ~started_at
        ~prog:prog_str
        ~args:args_list
        ~dir:dir_str
        ~targets
        ~job_slots:metadata.job_slots
        ~categories:metadata.categories
    in
    let local () =
      let t =
        spawn
          ?dir
          ~env
          ~prepared_outputs
          ~stdin:stdin_from
          ~queued
          ~setpgid
          ~prog
          ~args
          ~metadata
          ~timeout
          ~sandbox
          ()
      in
      let* () = start_running_job (Some t.pid) ~started_at:t.started_at in
      let* process_info, termination_reason = await ?cancellation ~timeout t in
      let times =
        { Proc.Times.elapsed_time = Time.diff process_info.end_time t.started_at
        ; resource_usage = process_info.resource_usage
        }
      in
      let+ () =
        Running_jobs.stop
          id
          ~elapsed:times.elapsed_time
          ~exit_code:(exit_code_of_status process_info.status)
      in
      t, process_info, termination_reason, times, None, []
    in
    let* t, process_info, termination_reason, times, remote_started_at, trace_args =
      match build with
      | None -> local ()
      | Some build ->
        (match Build.action_runner build with
         | None -> local ()
         | Some action_runner ->
           (match
              runner_request
                ~dir
                ~env
                ~metadata
                ~prog
                ~args
                ~stdin_from
                ~stdout_to:prepared_outputs.stdout
                ~stderr_to:prepared_outputs.stderr
                ~setpgid
                ~timeout
                ~queued
            with
            | None -> local ()
            | Some request ->
              Io.release prepared_outputs.stdout;
              Io.release prepared_outputs.stderr;
              let started_at_local = Time.now () in
              let* () = start_running_job None ~started_at:started_at_local in
              let* res =
                Fiber.collect_errors (fun () ->
                  Action_runner.exec_process
                    action_runner
                    ~run_id:(Build.run_id build)
                    ~cancellation:(Build.cancellation build)
                    request)
              in
              (match res with
               | Error exns ->
                 let elapsed = Time.diff (Time.now ()) started_at_local in
                 let* () = Running_jobs.stop id ~elapsed ~exit_code:None in
                 Fiber.reraise_all exns
               | Ok
                   { Process_runner.started_at
                   ; process_info
                   ; termination_reason
                   ; times
                   ; trace_args
                   } ->
                 let+ () =
                   Running_jobs.stop
                     id
                     ~elapsed:times.elapsed_time
                     ~exit_code:(exit_code_of_status process_info.status)
                 in
                 let dummy_process =
                   { started_at
                   ; pid = process_info.pid
                   ; is_process_group_leader = Option.is_some setpgid
                   ; response_file = None
                   ; stdout = prepared_outputs.stdout_capture
                   ; stderr = prepared_outputs.stderr_capture
                   ; stdout_on_success = prepared_outputs.stdout_on_success
                   ; stderr_on_success = prepared_outputs.stderr_on_success
                   ; stdout_limit = prepared_outputs.stdout_limit
                   ; stderr_limit = prepared_outputs.stderr_limit
                   }
                 in
                 ( dummy_process
                 , process_info
                 , termination_reason
                 , times
                 , Some started_at
                 , trace_args ))))
    in
    Option.iter build ~f:(fun (_ : Build.t) ->
      let user_cpu_time, system_cpu_time =
        match times.resource_usage with
        | None -> None, None
        | Some { Proc.Resource_usage.user_cpu_time; system_cpu_time; _ } ->
          Some user_cpu_time, Some system_cpu_time
      in
      Metrics.Build.add_process_times
        ~elapsed_time:times.elapsed_time
        ~user_cpu_time
        ~system_cpu_time);
    let result = Result.make t process_info fail_mode in
    (match remote_started_at with
     | None ->
       report_process_finished
         ~metadata
         ~dir
         ~prog:prog_str
         ~pid:t.pid
         ~args
         ~started_at:t.started_at
         ~exit_status:result.exit_status
         ~stdout:result.stdout
         ~stderr:result.stderr
         times
     | Some started_at ->
       Dune_trace.emit Process (fun () ->
         Dune_trace.Event.process_start
           ~extra_args:trace_args
           ~targets:(targets_of_purpose metadata.purpose)
           ~pid:process_info.pid
           ~dir
           ~prog:prog_str
           ~args
           ~timeout
           ~name:metadata.Process_metadata.name
           ~categories:metadata.Process_metadata.categories
           ~started_at
           ~queued
           ~job_slots:metadata.job_slots);
       report_process_finished
         ~extra_args:trace_args
         ~metadata
         ~dir
         ~prog:prog_str
         ~pid:process_info.pid
         ~args
         ~started_at
         ~exit_status:result.exit_status
         ~stdout:result.stdout
         ~stderr:result.stderr
         times);
    Fiber.return
      (match termination_reason with
       | Cancel ->
         (* if the cancellation token was fired, then we:

            1) aren't interested in printing the output from the cancelled job

            2) allowing callers to continue work with the already stale value
            we're about to return. *)
         Result.close result;
         raise (Memo.Non_reproducible Scheduler.Run.Build_cancelled)
       | Timeout -> `Timeout, times
       | Normal ->
         let output = Result.Out.get result.stdout ^ Result.Out.get result.stderr in
         Log.command ~command_line ~output ~exit_status:process_info.status;
         let res =
           match display, result.exit_status, output with
           | Quiet, Ok n, "" -> n (* Optimisation for the common case *)
           | Verbose, _, _ ->
             Handle_exit_status.verbose
               result.exit_status
               ~id
               ~metadata
               ~dir
               ~command_line:fancy_command_line
               ~output
           | _ ->
             Handle_exit_status.non_verbose
               result.exit_status
               ~prog:prog_str
               ~dir
               ~command_line
               ~output
               ~metadata
               ~verbosity:display
               ~has_unexpected_stdout:result.stdout.unexpected_output
               ~has_unexpected_stderr:result.stderr.unexpected_output
         in
         Result.close result;
         `Finished res, times))
;;

let run_with_job_slot
      ~job_slot
      ~dir
      ~display
      ~stdout_to
      ~stderr_to
      ~stdin_from
      ~env
      ~metadata
      fail_mode
      prog
      args
  =
  let+ run, _ =
    run_internal
      ~job_slot:(Some job_slot)
      ~dir
      ~display
      ~stdout_to
      ~stderr_to
      ~stdin_from
      ~env
      ~metadata
      fail_mode
      prog
      (Array.Immutable.of_list args)
  in
  Failure_mode.map_result fail_mode run ~f:ignore
;;

let run_with_array_args
      ?dir
      ~display
      ?stdout_to
      ?stderr_to
      ?stdin_from
      ?env
      ?metadata
      ?build
      ?sandbox
      fail_mode
      prog
      args
  =
  let+ run, _ =
    run_internal
      ~job_slot:None
      ?dir
      ~display
      ?stdout_to
      ?stderr_to
      ?stdin_from
      ?env
      ?metadata
      ?build
      ?sandbox
      fail_mode
      prog
      args
  in
  Failure_mode.map_result fail_mode run ~f:ignore
;;

let run
      ?dir
      ~display
      ?stdout_to
      ?stderr_to
      ?stdin_from
      ?env
      ?metadata
      ?build
      ?sandbox
      fail_mode
      prog
      args
  =
  run_with_array_args
    ?dir
    ~display
    ?stdout_to
    ?stderr_to
    ?stdin_from
    ?env
    ?metadata
    ?build
    ?sandbox
    fail_mode
    prog
    (Array.Immutable.of_list args)
;;

let run_with_times
      ?dir
      ~display
      ?stdout_to
      ?stderr_to
      ?stdin_from
      ?env
      ?metadata
      ?build
      fail_mode
      prog
      args
  =
  let+ code, times =
    run_internal
      ~job_slot:None
      ?dir
      ~display
      ?stdout_to
      ?stderr_to
      ?stdin_from
      ?env
      ?metadata
      ?build
      fail_mode
      prog
      (Array.Immutable.of_list args)
  in
  Failure_mode.map_result fail_mode code ~f:(fun () -> times)
;;

let run_capture_gen
      ?dir
      ~display
      ?stderr_to
      ?stdin_from
      ?env
      ?metadata
      ?build
      ?sandbox
      fail_mode
      prog
      args
      ~f
  =
  let fn = Temp.create File ~prefix:"dune" ~suffix:"output" in
  let+ run, _ =
    run_internal
      ~job_slot:None
      ?dir
      ~display
      ~stdout_to:(Io.file fn Io.Out)
      ?stderr_to
      ?stdin_from
      ?env
      ?metadata
      ?build
      ?sandbox
      fail_mode
      prog
      (Array.Immutable.of_list args)
  in
  Failure_mode.map_result fail_mode run ~f:(fun () ->
    let x = f fn in
    Temp.destroy File fn;
    x)
;;

let run_capture = run_capture_gen ~f:Stdune.Io.read_file_exn
let run_capture_lines = run_capture_gen ?sandbox:None ~f:Stdune.Io.lines_of_file

let run_capture_zero_separated =
  run_capture_gen ?sandbox:None ~f:Stdune.Io.zero_strings_of_file
;;

let run_capture_line
      ?dir
      ~display
      ?stderr_to
      ?stdin_from
      ?env
      ?metadata
      ?build
      fail_mode
      prog
      args
  =
  run_capture_gen
    ?dir
    ~display
    ?stderr_to
    ?stdin_from
    ?env
    ?metadata
    ?build
    ?sandbox:None
    fail_mode
    prog
    args
    ~f:(fun fn ->
      match Stdune.Io.lines_of_file fn with
      | [ x ] -> x
      | l ->
        let cmdline =
          let prog = Path.reach_for_running ?from:dir prog in
          let prog_display = String.concat (prog :: args) ~sep:" " in
          match dir with
          | None -> prog_display
          | Some dir -> sprintf "cd %s && %s" (Path.to_string dir) prog_display
        in
        let metadata = Option.value metadata ~default:Process_metadata.default in
        let { Process_metadata.loc; compound; _ } = metadata in
        let paragraphs =
          match l with
          | [] -> [ Pp.textf "Command returned nothing: %s" cmdline ]
          | _ ->
            [ Pp.textf "command returned too many lines: %s" cmdline
            ; Pp.vbox
                (Pp.concat_map l ~sep:Pp.cut ~f:(fun line ->
                   Pp.seq (Pp.verbatim "> ") (Pp.verbatim line)))
            ]
        in
        User_error.raise ?loc ~compound paragraphs)
;;

let run_inherit_std_in_out =
  let external_ ch =
    let fd = Io.descr_of_channel ch in
    { Io.kind = External; fd = lazy fd; channel = lazy ch; status = Keep_open }
  in
  fun ?dir ?env prog args ->
    run_internal
      ~job_slot:None
      ?dir
      ?env
      ~display:Display.Quiet
      ~stdout_to:(external_ (Out_chan stdout))
      ~stderr_to:(external_ (Out_chan stderr))
      ~stdin_from:(external_ (In_chan stdin))
      ~setpgid:None
      Return
      prog
      (Array.Immutable.of_list args)
    >>| fst
    >>| Failure_mode.exit_code_of_result
;;
