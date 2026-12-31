open Import
open Memo.O

let is_opam_format src filename =
  try
    let _ = Opam_file_parser.parse ~filename src in
    true
  with
  | Opam_file_parser.Parse_error _ -> false
;;

let default _ = ""
let unquoted env write s = write @@ OpamFilter.expand_string ~default env s

let expand_interpolations_in_opam src env write =
  (* Determine if the input file parses in opam-file-format *)
  let quoted s =
    write @@ OpamFilter.expand_string ~escape_value:OpamFilter.escape_value ~default env s
  in
  OpamInterpLexer.main (unquoted env write) quoted (Lexing.from_string src)
;;

let expand_interpolations_line_wise lines env write =
  let rec aux = function
    | [] -> ()
    | line :: lines ->
      unquoted env write line;
      write "\n";
      aux lines
  in
  aux lines
;;

let subst env ~src ~dst =
  let contents =
    let contents = Io.read_file_exn src in
    if is_opam_format contents (Path.to_string src)
    then `Opam contents
    else `Lines (String.split_lines contents)
  in
  let expand =
    match contents with
    | `Opam contents -> expand_interpolations_in_opam contents
    | `Lines lines -> expand_interpolations_line_wise lines
  in
  let variables =
    let write _ = () in
    let variables = ref OpamFilter.Full_variable.Set.empty in
    let env var =
      variables := OpamFilter.Full_variable.Set.add !variables var;
      None
    in
    expand env write;
    !variables
  in
  let+ expansions =
    let+ expanded =
      OpamFilter.Full_variable.Set.to_list variables
      |> Memo.List.map ~f:(fun var ->
        let+ value = env var in
        var, value)
    in
    OpamFilter.Full_variable.Map.of_list_exn expanded
  in
  let env var = OpamFilter.Full_variable.Map.find_exn expansions var in
  Io.with_file_out (Path.build dst) ~f:(fun oc ->
    expand env (fun s -> output_string oc s))
;;
