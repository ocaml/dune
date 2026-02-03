open Import
open Pp.O
module Format = Stdlib.Format

type dune_file =
  | OCaml_syntax of Loc.t
  | Sexps of Cst.t list

let parse lb =
  if Dune_file_script.is_script lb
  then OCaml_syntax (Loc.of_lexbuf lb)
  else Sexps (Parser.parse lb ~mode:Cst)
;;

let preserved_block_lines ~version (sexp : Cst.t) =
  match sexp with
  | Block_string (_, { Block_string.lines; parts = _ }) when version >= (3, 26) ->
    Some lines
  | _ -> None
;;

let ends_with_cut ~version sexp = Option.is_some (preserved_block_lines ~version sexp)

let rec contains_preserved_block ~version (sexp : Cst.t) =
  match sexp with
  | Block_string _ -> ends_with_cut ~version sexp
  | List (_, sexps) -> List.exists sexps ~f:(contains_preserved_block ~version)
  | Atom _ | Quoted_string _ | Template _ | Comment _ -> false
;;

let can_be_displayed_wrapped ~version =
  List.for_all ~f:(fun (c : Cst.t) ->
    match c with
    | Atom _ | Quoted_string _ | Template _ | List (_, []) -> true
    | Block_string _ | List (_, [ _ ]) -> not (contains_preserved_block ~version c)
    | List _ | Comment _ -> false)
;;

let pp_simple t = Cst.abstract t |> Option.value_exn |> Ast.remove_locs |> Dune_sexp.pp

let print_wrapped_list ~version x =
  let inner = Pp.concat_map ~sep:Pp.space ~f:pp_simple x in
  if version < (2, 8)
  then Pp.char '(' ++ Pp.hovbox ~indent:1 inner ++ Pp.char ')'
  else Pp.hvbox ~indent:1 (Pp.char '(' ++ inner ++ Pp.char ')')
;;

let pp_block_lines lines = Pp.concat_map lines ~sep:Pp.cut ~f:Pp.verbatim
let pp_comment_line l = Pp.char ';' ++ Pp.verbatim l
let pp_comment lines = Pp.vbox (Pp.concat_map ~sep:Pp.cut ~f:pp_comment_line lines)
let pp_break attached = if attached then Pp.char ' ' else Pp.cut

let rec pp_sexp ~version : Cst.t -> _ = function
  | (Atom _ | Quoted_string _ | Template _) as sexp -> pp_simple sexp
  | Block_string _ as sexp ->
    (match preserved_block_lines ~version sexp with
     | Some lines -> Pp.vbox (pp_block_lines lines ++ Pp.cut)
     | None -> pp_simple sexp)
  | List (_, sexps) ->
    Pp.vbox
      ~indent:1
      (if can_be_displayed_wrapped ~version sexps
       then print_wrapped_list ~version sexps
       else pp_sexp_list ~version sexps)
  | Comment (_, c) -> pp_comment c

and pp_sexp_list ~version sexps =
  Pp.char '(' ++ pp_list_with_comments ~version sexps ++ Pp.char ')'

and pp_list_with_comments ~version : Cst.t list -> _ = function
  | x :: Comment (loc, c) :: xs ->
    let break =
      if ends_with_cut ~version x
      then Pp.nop
      else pp_break (Loc.on_same_line (Cst.loc x) loc)
    in
    pp_sexp ~version x
    ++ break
    ++ pp_comment c
    ++ Pp.cut
    ++ pp_list_with_comments ~version xs
  | Comment (_, c) :: xs -> pp_comment c ++ Pp.cut ++ pp_list_with_comments ~version xs
  | [ x ] -> pp_sexp ~version x
  | x :: (y :: _ as xs) ->
    let pp_x =
      match preserved_block_lines ~version x with
      | Some lines when ends_with_cut ~version y ->
        (* Adjacent block strings must be separated by an empty line. Print it
           unindented to avoid trailing whitespace. *)
        Pp.vbox (pp_block_lines lines) ++ Pp.char '\n' ++ Pp.cut
      | Some _ -> pp_sexp ~version x
      | None -> pp_sexp ~version x ++ Pp.cut
    in
    pp_x ++ pp_list_with_comments ~version xs
  | [] -> Pp.nop
;;

let pp_top_sexp ~version sexp =
  pp_sexp ~version sexp ++ if ends_with_cut ~version sexp then Pp.nop else Pp.char '\n'
;;

let pp_top_sexps ~version = Pp.concat_map ~sep:Pp.newline ~f:(pp_top_sexp ~version)

let format_string ~version input =
  match parse (Lexing.from_string input) with
  | OCaml_syntax _ -> User_error.raise [ Pp.text "OCaml syntax is not supported." ]
  | Sexps sexps -> Format.asprintf "%a%!" Pp.to_fmt (pp_top_sexps ~version sexps)
;;

let format_to_channel ~version ~src oc =
  match Io.with_lexbuf_from_file src ~f:parse with
  | OCaml_syntax _ -> Io.with_file_in src ~f:(fun ic -> Io.copy_channels ic oc)
  | Sexps sexps ->
    let oc = Format.formatter_of_out_channel oc in
    Format.fprintf oc "%a%!" Pp.to_fmt (pp_top_sexps ~version sexps)
;;

let format_action ~version ~src ~dst =
  Path.build dst |> Io.with_file_out ~f:(format_to_channel ~version ~src)
;;
