open Import

type t =
  { state : Monitor_state.t
  ; quiet : bool
  ; output : Format.formatter
  ; mutable last_status : string option
  }

let create ~quiet ~output state = { state; quiet; output; last_status = None }

let render_pp_plain ~margin pp =
  let buf = Buffer.create 128 in
  let fmt = Format.formatter_of_buffer buf in
  Format.pp_set_margin fmt margin;
  Pp.to_fmt fmt (Pp.map_tags pp ~f:(fun _ -> ()));
  Format.pp_print_flush fmt ();
  Buffer.contents buf
;;

let print_pp ~output pp =
  let s = render_pp_plain ~margin:80 pp in
  if String.ends_with ~suffix:"\n" s
  then Format.fprintf output "%s%!" s
  else Format.fprintf output "%s\n%!" s
;;

let print_status t =
  if not t.quiet
  then (
    let status =
      render_pp_plain
        ~margin:max_int
        (Pp.hbox (Monitor_state.format_status_plain t.state))
    in
    match t.last_status with
    | Some prev when String.equal prev status -> ()
    | _ ->
      t.last_status <- Some status;
      Format.fprintf t.output "%s\n%!" status)
;;

let print_diagnostic ~output diag =
  let msg = Dune_rpc.Private.Diagnostic.to_user_message diag in
  print_pp ~output (User_message.pp msg)
;;

let print_diagnostics t diags =
  List.iter diags ~f:(print_diagnostic ~output:t.output);
  print_status t
;;

let refresh t =
  t.last_status <- None;
  List.iter
    (Monitor_state.current_diagnostics t.state)
    ~f:(print_diagnostic ~output:t.output);
  print_status t
;;

let print_disconnected t =
  t.last_status <- None;
  let msg = User_error.make [ Pp.text "Lost connection to server." ] in
  print_pp ~output:t.output (User_message.pp msg)
;;

let print_error ~output text =
  let msg = User_error.make [ Pp.text text ] in
  print_pp ~output (User_message.pp msg)
;;
