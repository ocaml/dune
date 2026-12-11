open Import

type t =
  { state : Monitor_state.t
  ; output : Format.formatter
  ; mutable last_status : string option
  }

let create ~output state = { state; output; last_status = None }

let print_pp ~output pp =
  let s = Drawing.pp_to_plain_string ~margin:80 pp in
  if String.ends_with ~suffix:"\n" s
  then Format.fprintf output "%s%!" s
  else Format.fprintf output "%s\n%!" s
;;

let print_status t =
  let status =
    Drawing.pp_to_plain_string
      ~margin:max_int
      (Pp.hbox (Monitor_state.format_status_plain t.state))
  in
  match t.last_status with
  | Some prev when String.equal prev status -> ()
  | _ ->
    t.last_status <- Some status;
    Format.fprintf t.output "%s\n%!" status
;;

let print_diagnostic ~output diag = print_pp ~output (Drawing.diagnostic_pp diag)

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
