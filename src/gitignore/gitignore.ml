open Stdune
module Rule = Pattern_lexer.Rule
module Segment = Pattern_lexer.Segment

module Status = struct
  type t =
    | Ignored
    | Unignored
    | Unmatched

  let repr =
    Repr.variant
      "gitignore-status"
      [ Repr.case0 "Ignored" ~test:(function
          | Ignored -> true
          | Unignored | Unmatched -> false)
      ; Repr.case0 "Unignored" ~test:(function
          | Unignored -> true
          | Ignored | Unmatched -> false)
      ; Repr.case0 "Unmatched" ~test:(function
          | Unmatched -> true
          | Ignored | Unignored -> false)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr

  let equal a b =
    match a, b with
    | Ignored, Ignored | Unignored, Unignored | Unmatched, Unmatched -> true
    | (Ignored | Unignored | Unmatched), _ -> false
  ;;
end

let not_slash = Re.compl [ Re.char '/' ]
let any_dirs = Re.opt (Re.seq [ Re.rep Re.any; Re.char '/' ])
let any_path = Re.seq [ not_slash; Re.rep Re.any ]

let rec compile_anchored_segments = function
  | [] -> Re.empty
  | [ Segment.Double_star ] -> any_path
  | [ Segment.Re re ] -> re
  | Segment.Double_star :: rest -> Re.seq [ any_dirs; compile_anchored_segments rest ]
  | [ Segment.Re re; Segment.Double_star ] -> Re.seq [ re; Re.char '/'; any_path ]
  | Segment.Re re :: Segment.Double_star :: rest ->
    Re.seq [ re; Re.char '/'; any_dirs; compile_anchored_segments rest ]
  | Segment.Re re :: rest -> Re.seq [ re; Re.char '/'; compile_anchored_segments rest ]
;;

module Compiled_rule = struct
  type t =
    | Unanchored_both of Re.t
    | Unanchored_dir of Re.t
    | Full of Re.t
end

let compile_line ({ Rule.dir_only; anchored; _ }, segments) =
  match anchored, dir_only, segments with
  | false, false, [ Segment.Re re ] -> Compiled_rule.Unanchored_both re
  | false, true, [ Segment.Re re ] -> Compiled_rule.Unanchored_dir re
  | _, _, _ ->
    let body = compile_anchored_segments segments in
    let dir_suffix = if dir_only then Re.char '/' else Re.opt (Re.char '/') in
    Compiled_rule.Full (Re.seq [ body; dir_suffix ])
;;

type matcher =
  | Empty
  | Positive of Re.re
  | With_negation of Re.re

type t =
  { rules : Rule.t list
  ; re : Re.t
  ; matcher : matcher
  }

let empty = { rules = []; re = Re.empty; matcher = Empty }

let is_empty t =
  match t.matcher with
  | Empty -> true
  | Positive _ | With_negation _ -> false
;;

let to_re t = t.re
let repr = Repr.view (Repr.list Rule.repr) ~to_:(fun t -> t.rules)
let to_dyn = Repr.to_dyn repr
let equal a b = List.equal Rule.equal a.rules b.rules

let alt_opt = function
  | [] -> None
  | [ r ] -> Some r
  | rs -> Some (Re.alt rs)
;;

(* Factor [any_dirs] and trailing-slash suffixes once per same-polarity block
   so unanchored rules share a single prefix and suffix in the NFA/DFA. *)
let compile_block rules =
  let rec partition both dir full = function
    | [] -> List.rev both, List.rev dir, List.rev full
    | Compiled_rule.Unanchored_both r :: rest -> partition (r :: both) dir full rest
    | Compiled_rule.Unanchored_dir r :: rest -> partition both (r :: dir) full rest
    | Compiled_rule.Full r :: rest -> partition both dir (r :: full) rest
  in
  let both, dir, full = partition [] [] [] rules in
  let unanchored_parts =
    List.filter_opt
      [ Option.map (alt_opt both) ~f:(fun r -> Re.seq [ r; Re.opt (Re.char '/') ])
      ; Option.map (alt_opt dir) ~f:(fun r -> Re.seq [ r; Re.char '/' ])
      ]
  in
  let parts =
    match alt_opt unanchored_parts with
    | None -> full
    | Some u -> Re.seq [ any_dirs; u ] :: full
  in
  Option.value (alt_opt parts) ~default:Re.empty
;;

(* Group consecutive rules with the same polarity into blocks so that the
   entire .gitignore compiles into a single Re.t using Re.first and Re.mark.
   Input is already in reverse (highest-precedence first) order. *)
let group_blocks rev_rules =
  let rec loop acc = function
    | [] -> List.rev acc
    | (negated, r) :: rest ->
      let group, rest = take_same negated [ r ] rest in
      loop ((negated, List.rev group) :: acc) rest
  and take_same negated acc = function
    | (n, r) :: rest when Bool.equal n negated -> take_same negated (r :: acc) rest
    | rest -> acc, rest
  in
  loop [] rev_rules
;;

let parse contents =
  match Pattern_lexer.parse contents with
  | [] -> empty
  | parsed ->
    let rules = List.map parsed ~f:fst in
    let has_negation = List.exists rules ~f:(fun (r : Rule.t) -> r.negated) in
    let re, matcher =
      if not has_negation
      then (
        let branch = compile_block (List.map parsed ~f:compile_line) in
        let re = Re.seq [ Re.bos; branch; Re.eos ] in
        re, Positive (Re.compile re))
      else (
        let rev_rules =
          List.rev_map parsed ~f:(fun ((rule, _) as entry) ->
            rule.Rule.negated, compile_line entry)
        in
        let branches =
          group_blocks rev_rules
          |> List.map ~f:(fun (negated, block) ->
            let branch = compile_block block in
            if negated then branch else snd (Re.mark branch))
        in
        let re = Re.seq [ Re.bos; Re.first (Re.alt branches); Re.eos ] in
        re, With_negation (Re.compile re))
    in
    { rules; re; matcher }
;;

let match_entry t ~path ~is_dir =
  match t.matcher with
  | Empty -> Status.Unmatched
  | Positive re ->
    let subject = if is_dir then path ^ "/" else path in
    if Re.execp re subject then Status.Ignored else Status.Unmatched
  | With_negation re ->
    let subject = if is_dir then path ^ "/" else path in
    (match Re.exec_opt re subject with
     | None -> Status.Unmatched
     | Some group ->
       if Re.Mark.Set.is_empty (Re.Mark.all group)
       then Status.Unignored
       else Status.Ignored)
;;

let is_ignored t ~path ~is_dir =
  match t.matcher with
  | Empty -> false
  | Positive _ | With_negation _ ->
    let rec check_ancestors from =
      match String.index_from_opt path from '/' with
      | None -> Status.equal (match_entry t ~path ~is_dir) Ignored
      | Some slash ->
        (match match_entry t ~path:(String.sub path ~pos:0 ~len:slash) ~is_dir:true with
         | Ignored -> true
         | Unignored | Unmatched -> check_ancestors (slash + 1))
    in
    check_ancestors 0
;;

module Stack = struct
  let gitignore_is_empty = is_empty
  let gitignore_match_entry = match_entry

  type layer =
    { prefix : string
    ; gitignore : t
    }

  type t = layer list

  let empty = []
  let is_empty = List.is_empty

  let add t gitignore =
    if gitignore_is_empty gitignore then t else { prefix = ""; gitignore } :: t
  ;;

  let descend t ~dir =
    match t with
    | [] -> []
    | _ ->
      List.map t ~f:(fun { prefix; gitignore } ->
        { prefix = prefix ^ dir ^ "/"; gitignore })
  ;;

  let rec is_ignored t ~name ~is_dir =
    match t with
    | [] -> false
    | { prefix; gitignore } :: rest ->
      let path = if String.is_empty prefix then name else prefix ^ name in
      (match gitignore_match_entry gitignore ~path ~is_dir with
       | Ignored -> true
       | Unignored -> false
       | Unmatched -> is_ignored rest ~name ~is_dir)
  ;;
end
