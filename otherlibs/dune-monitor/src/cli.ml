open Import

let split_eq_options argv =
  let option_prefixes = [ "--display="; "--root="; "--build-dir="; "--trace-file=" ] in
  let rec loop acc after_dd = function
    | [] -> List.rev acc
    | "--" :: rest when not after_dd -> loop ("--" :: acc) true rest
    | arg :: rest when after_dd -> loop (arg :: acc) true rest
    | arg :: rest ->
      let split =
        List.find_map option_prefixes ~f:(fun prefix ->
          let plen = String.length prefix in
          if
            String.length arg >= plen
            && String.equal (String.sub arg ~pos:0 ~len:plen) prefix
          then (
            let flag = String.sub prefix ~pos:0 ~len:(plen - 1) in
            let value = String.sub arg ~pos:plen ~len:(String.length arg - plen) in
            Some (flag, value))
          else None)
      in
      (match split with
       | Some (flag, value) -> loop (value :: flag :: acc) false rest
       | None -> loop (arg :: acc) false rest)
  in
  match Array.to_list argv with
  | [] -> argv
  | prog :: args -> Array.of_list (prog :: loop [] false args)
;;

let resolve_mode ~plain ~display ~interactive =
  let requested_display =
    match display with
    | None -> Ok None
    | Some ("progress" | "short" | "verbose") -> Ok (Some `Plain)
    | Some "quiet" -> Ok (Some `Quiet)
    | Some "tui" -> Ok (Some `Tui)
    | Some other -> Error (Printf.sprintf "invalid --display mode %S" other)
  in
  Result.map requested_display ~f:(fun requested_display ->
    match plain, requested_display with
    | _, Some `Quiet -> Client.Plain { quiet = true }
    | true, _ -> Client.Plain { quiet = false }
    | false, Some `Plain -> Client.Plain { quiet = false }
    | false, Some `Tui -> Client.Tui
    | false, None -> if interactive then Client.Tui else Client.Plain { quiet = false })
;;
