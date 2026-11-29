module String = Stdlib.StringLabels

type t = exn

external raise : exn -> _ = "%raise"
external raise_notrace : exn -> _ = "%raise_notrace"
external reraise : exn -> _ = "%reraise"

let protectx x ~f ~finally =
  match f x with
  | y ->
    finally x;
    y
  | exception e ->
    finally x;
    raise e
;;

let protect ~f ~finally = protectx () ~f ~finally
let raise_with_backtrace = Printexc.raise_with_backtrace

let try_all fs =
  let rec loop first_exn = function
    | [] ->
      (match first_exn with
       | None -> ()
       | Some (exn, bt) -> raise_with_backtrace exn bt)
    | f :: rest ->
      (match f () with
       | () -> loop first_exn rest
       | exception exn ->
         let first_exn =
           match first_exn with
           | Some _ -> first_exn
           | None -> Some (exn, Printexc.get_raw_backtrace ())
         in
         loop first_exn rest)
  in
  loop None fs
;;

let pp_uncaught ~backtrace fmt exn =
  let s =
    Printf.sprintf "%s\n%s" (Printexc.to_string exn) backtrace
    |> String_split.split_lines
    |> List.map ~f:(Printf.sprintf "| %s")
    |> String.concat ~sep:"\n"
  in
  let line = String.make 71 '-' in
  Format.fprintf
    fmt
    "/%s\n| @{<error>Internal error@}: Uncaught exception.\n%s\n\\%s@."
    line
    s
    line
;;

let pp exn = Pp.text (Printexc.to_string exn)
let equal = ( = )
let hash = Stdlib.Hashtbl.hash
let to_dyn exn = Dyn.String (Printexc.to_string exn)
