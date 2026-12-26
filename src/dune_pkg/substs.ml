open Import
open Memo.O

module Variable = struct
  type t =
    | Global of Package_variable_name.t
    | Package of Package_variable.t
end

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
    write
    @@ OpamFilter.expand_string_aux ~escape_value:OpamFilter.escape_value ~default env s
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

let package_variable self ({ scope; variable = name } : OpamFilter.Full_variable.t) =
  match scope with
  | Global ->
    if Package_variable_name.equal Package_variable_name.name name
    then Variable.Package { Package_variable.scope = Self; name }
    else if Package_variable_name.equal name Package_variable_name.version
    then Variable.Package { Package_variable.scope = Self; name }
    else Variable.Global name
  | Self -> Variable.Package { Package_variable.scope = Package self; name }
  | Package p ->
    Variable.Package
      { Package_variable.scope = Package (Package_name.of_opam_package_name p); name }
;;

let subst env self ~src ~dst =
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
  let env full_variable = env (package_variable self full_variable) in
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
  Io.with_file_out (Path.build dst) ~f:(fun oc -> expand env (output_string oc))
;;
