open Import

module Style = struct
  type t =
    | Quiet
    | Short
    | Normal
    | Verbose
end

type t =
  { state : Monitor_state.t
  ; style : Style.t
  ; output : Format.formatter
  ; mutable last_status : string option
  }

let create ~style ~output state = { state; style; output; last_status = None }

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
  match t.style with
  | Quiet -> ()
  | Short | Normal | Verbose ->
    let status =
      render_pp_plain
        ~margin:max_int
        (Pp.hbox (Monitor_state.format_status_plain t.state))
    in
    (match t.last_status with
     | Some prev when String.equal prev status -> ()
     | _ ->
       t.last_status <- Some status;
       Format.fprintf t.output "%s\n%!" status)
;;

let first_non_empty_line s =
  String.split_lines s
  |> List.find_map ~f:(fun line ->
    let trimmed = String.trim line in
    if String.is_empty trimmed then None else Some trimmed)
  |> Option.value ~default:""
;;

let format_short_diagnostic (diag : Dune_rpc.Private.Diagnostic.t) =
  let severity =
    match diag.severity with
    | Some Warning -> "[WARN]"
    | Some Error | None -> "[ERR]"
  in
  let loc_part =
    match diag.loc with
    | None -> ""
    | Some { Lexbuf.Loc.start; _ } ->
      Printf.sprintf " %s:%d:" start.pos_fname start.pos_lnum
  in
  let body = first_non_empty_line (render_pp_plain ~margin:max_int diag.message) in
  let promo =
    match diag.promotion with
    | [] -> ""
    | _ -> " [promotable]"
  in
  Printf.sprintf "%s%s %s%s" severity loc_part body promo
;;

let print_diagnostic t (diag : Dune_rpc.Private.Diagnostic.t) =
  match t.style with
  | Short -> Format.fprintf t.output "%s\n%!" (format_short_diagnostic diag)
  | Quiet | Normal -> print_pp ~output:t.output (Drawing.diagnostic_pp diag)
  | Verbose ->
    print_pp ~output:t.output (Drawing.diagnostic_pp diag);
    Option.iter diag.directory ~f:(fun dir ->
      Format.fprintf t.output "Directory: %s\n%!" dir);
    List.iter
      diag.promotion
      ~f:(fun { Dune_rpc.Private.Diagnostic.Promotion.in_build; in_source } ->
        Format.fprintf t.output "Promotion: %s -> %s\n%!" in_build in_source)
;;

let print_diagnostics t diags =
  List.iter diags ~f:(print_diagnostic t);
  print_status t
;;

let refresh t =
  t.last_status <- None;
  List.iter (Monitor_state.current_diagnostics t.state) ~f:(print_diagnostic t);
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
