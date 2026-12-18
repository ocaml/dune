module Style = struct
  type t =
    | Loc
    | Error
    | Warning
    | Kwd
    | Id
    | Prompt
    | Hint
    | Details
    | Ok
    | Debug
    | Success
    | Ansi_styles of Ansi_color.Style.t list

  let repr =
    Repr.variant
      "user-message-style"
      [ Repr.case0 "Loc" ~test:(function
          | Loc -> true
          | _ -> false)
      ; Repr.case0 "Error" ~test:(function
          | Error -> true
          | _ -> false)
      ; Repr.case0 "Warning" ~test:(function
          | Warning -> true
          | _ -> false)
      ; Repr.case0 "Kwd" ~test:(function
          | Kwd -> true
          | _ -> false)
      ; Repr.case0 "Id" ~test:(function
          | Id -> true
          | _ -> false)
      ; Repr.case0 "Prompt" ~test:(function
          | Prompt -> true
          | _ -> false)
      ; Repr.case0 "Hint" ~test:(function
          | Hint -> true
          | _ -> false)
      ; Repr.case0 "Details" ~test:(function
          | Details -> true
          | _ -> false)
      ; Repr.case0 "Ok" ~test:(function
          | Ok -> true
          | _ -> false)
      ; Repr.case0 "Debug" ~test:(function
          | Debug -> true
          | _ -> false)
      ; Repr.case0 "Success" ~test:(function
          | Success -> true
          | _ -> false)
      ; Repr.case
          "Ansi_styles"
          (Repr.list (Repr.abstract Ansi_color.Style.to_dyn))
          ~proj:(function
            | Ansi_styles l -> Some l
            | _ -> None)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr

  let compare t1 t2 : Ordering.t =
    match t1, t2 with
    | Loc, Loc -> Eq
    | Loc, _ -> Lt
    | _, Loc -> Gt
    | Error, Error -> Eq
    | Error, _ -> Lt
    | _, Error -> Gt
    | Warning, Warning -> Eq
    | Warning, _ -> Lt
    | _, Warning -> Gt
    | Kwd, Kwd -> Eq
    | Kwd, _ -> Lt
    | _, Kwd -> Gt
    | Id, Id -> Eq
    | Id, _ -> Lt
    | _, Id -> Gt
    | Prompt, Prompt -> Eq
    | Prompt, _ -> Lt
    | _, Prompt -> Gt
    | Hint, Hint -> Eq
    | Hint, _ -> Lt
    | _, Hint -> Gt
    | Details, Details -> Eq
    | Details, _ -> Lt
    | _, Details -> Gt
    | Ok, Ok -> Eq
    | Ok, _ -> Lt
    | _, Ok -> Gt
    | Debug, Debug -> Eq
    | Debug, _ -> Lt
    | _, Debug -> Gt
    | Success, Success -> Eq
    | Success, _ -> Lt
    | _, Success -> Gt
    | Ansi_styles l1, Ansi_styles l2 ->
      List.compare l1 l2 ~compare:Ansi_color.Style.compare
  ;;
end

module Print_config = struct
  type t = Style.t -> Ansi_color.Style.t list

  let default : t = function
    | Loc -> [ `Bold ]
    | Error -> [ `Bold; `Fg_red ]
    | Warning -> [ `Bold; `Fg_magenta ]
    | Kwd -> [ `Bold; `Fg_blue ]
    | Id -> [ `Bold; `Fg_yellow ]
    | Prompt -> [ `Bold; `Fg_green ]
    | Hint -> [ `Italic ]
    | Details -> [ `Dim ]
    | Ok -> [ `Fg_green ]
    | Debug -> [ `Underline; `Fg_bright_cyan ]
    | Success -> [ `Bold; `Fg_green ]
    | Ansi_styles l -> l
  ;;
end

module Diff_annot = struct
  type t =
    { in_source : Path0.Source.t
    ; in_build : Path0.Build.t
    }

  let repr =
    Repr.record
      "user-message-diff-annot"
      [ Repr.field "in_source" Path0.Source.repr ~get:(fun t -> t.in_source)
      ; Repr.field "in_build" Path0.Build.repr ~get:(fun t -> t.in_build)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr

  let compare { in_source; in_build } t =
    let open Ordering.O in
    let= () = Path0.Local_gen.compare in_source t.in_source in
    Path0.Local_gen.compare in_build t.in_build
  ;;
end

module Severity = struct
  type t =
    | Error
    | Warning

  module T = struct
    type nonrec t = t

    let repr =
      Repr.variant
        "user-message-severity"
        [ Repr.case0 "Error" ~test:(function
            | Error -> true
            | _ -> false)
        ; Repr.case0 "Warning" ~test:(function
            | Warning -> true
            | _ -> false)
        ]
    ;;
  end

  let repr = T.repr

  include Repr.Poly (T)
end

type t =
  { loc : Loc0.t option
  ; paragraphs : Style.t Pp.t list
  ; hints : Style.t Pp.t list
  ; compound : compound list
  ; context : string option
  ; dir : string option
  ; has_embedded_location : bool
  ; needs_stack_trace : bool
  ; promotion : Diff_annot.t option
  }

and compound =
  { main : t
  ; related : t list
  ; severity : Severity.t
  }

let compound_repr_of_message repr =
  Repr.record
    "user-message-compound"
    [ Repr.field "main" repr ~get:(fun (t : compound) -> t.main)
    ; Repr.field "related" (Repr.list repr) ~get:(fun (t : compound) -> t.related)
    ; Repr.field "severity" Severity.repr ~get:(fun (t : compound) -> t.severity)
    ]
;;

let repr =
  Repr.fix (fun repr ->
    let pp_list = Repr.list (Repr.abstract (Pp.to_dyn Style.to_dyn)) in
    Repr.record
      "user-message"
      [ Repr.field "loc" (Repr.option (Repr.abstract Loc0.to_dyn)) ~get:(fun t -> t.loc)
      ; Repr.field "paragraphs" pp_list ~get:(fun t -> t.paragraphs)
      ; Repr.field "hints" pp_list ~get:(fun t -> t.hints)
      ; Repr.field
          "compound"
          (Repr.list (compound_repr_of_message repr))
          ~get:(fun t -> t.compound)
      ; Repr.field "context" (Repr.option Repr.string) ~get:(fun t -> t.context)
      ; Repr.field "dir" (Repr.option Repr.string) ~get:(fun t -> t.dir)
      ; Repr.field "has_embedded_location" Repr.bool ~get:(fun t ->
          t.has_embedded_location)
      ; Repr.field "needs_stack_trace" Repr.bool ~get:(fun t -> t.needs_stack_trace)
      ; Repr.field "promotion" (Repr.option Diff_annot.repr) ~get:(fun t -> t.promotion)
      ])
;;

let to_dyn = Repr.to_dyn repr

module Compound = struct
  type nonrec t = compound =
    { main : t
    ; related : t list
    ; severity : Severity.t
    }

  let repr = compound_repr_of_message repr
  let to_dyn = Repr.to_dyn repr
end

let rec compare
          { loc
          ; paragraphs
          ; hints
          ; compound
          ; context
          ; dir
          ; has_embedded_location
          ; needs_stack_trace
          ; promotion
          }
          t
  =
  let open Ordering.O in
  let= () = Option.compare Loc0.compare loc t.loc in
  let compare_pp = Pp.compare ~compare:Style.compare in
  let= () = List.compare paragraphs t.paragraphs ~compare:compare_pp in
  let= () = List.compare hints t.hints ~compare:compare_pp in
  let= () = List.compare compound t.compound ~compare:compare_compound in
  let= () = Option.compare String.compare context t.context in
  let= () = Option.compare String.compare dir t.dir in
  let= () = Bool.compare has_embedded_location t.has_embedded_location in
  let= () = Bool.compare needs_stack_trace t.needs_stack_trace in
  Option.compare Diff_annot.compare promotion t.promotion

and compare_compound { main; related; severity } t =
  let open Ordering.O in
  let= () = compare main t.main in
  let= () = List.compare related t.related ~compare in
  Severity.compare severity t.severity
;;

let equal a b = Ordering.is_eq (compare a b)

let make
      ?(has_embedded_location = false)
      ?(needs_stack_trace = false)
      ?loc
      ?prefix
      ?(hints = [])
      ?(compound = [])
      ?context
      ?dir
      ?promotion
      paragraphs
  =
  let paragraphs =
    match prefix, paragraphs with
    | None, l -> l
    | Some p, [] -> [ p ]
    | Some p, x :: l -> Pp.concat ~sep:Pp.space [ p; x ] :: l
  in
  { loc
  ; hints
  ; paragraphs
  ; compound
  ; context
  ; dir
  ; has_embedded_location
  ; needs_stack_trace
  ; promotion
  }
;;

let boxed_paragraphs ~paragraphs ~hints =
  let open Pp.O in
  let paragraphs =
    match hints with
    | [] -> paragraphs
    | _ ->
      List.append
        paragraphs
        (List.map hints ~f:(fun hint ->
           Pp.tag Style.Hint (Pp.verbatim "Hint:") ++ Pp.space ++ hint))
  in
  List.map paragraphs ~f:Pp.box
;;

let pp_body { paragraphs; hints; _ } =
  Pp.vbox (Pp.concat ~sep:Pp.cut (boxed_paragraphs ~paragraphs ~hints))
;;

let pp
      { loc
      ; paragraphs
      ; hints
      ; compound = _
      ; context
      ; dir = _
      ; has_embedded_location = _
      ; needs_stack_trace = _
      ; promotion = _
      }
  =
  let paragraphs = boxed_paragraphs ~paragraphs ~hints in
  let paragraphs =
    match loc with
    | None -> paragraphs
    | Some loc ->
      let start = Loc0.start loc in
      let stop = Loc0.stop loc in
      let start_c = start.pos_cnum - start.pos_bol in
      let stop_c = stop.pos_cnum - start.pos_bol in
      let lnum =
        if start.pos_lnum = stop.pos_lnum
        then Printf.sprintf "line %d" start.pos_lnum
        else Printf.sprintf "lines %d-%d" start.pos_lnum stop.pos_lnum
      in
      Pp.box
        (Pp.tag
           Style.Loc
           (Pp.textf "File %S, %s, characters %d-%d:" start.pos_fname lnum start_c stop_c))
      :: paragraphs
  in
  let paragraphs =
    match context with
    | None | Some "default" | Some ".sandbox" -> paragraphs
    | Some context ->
      Pp.box (Pp.tag Style.Loc (Pp.textf "Context: %s" context)) :: paragraphs
  in
  Pp.vbox (Pp.concat_map paragraphs ~sep:Pp.nop ~f:(fun pp -> Pp.seq pp Pp.cut))
;;

let print ?(config = Print_config.default) t =
  Ansi_color.print (Pp.map_tags (pp t) ~f:config)
;;

let prerr ?(config = Print_config.default) t =
  Ansi_color.prerr (Pp.map_tags (pp t) ~f:config)
;;

(* As found here http://rosettacode.org/wiki/Levenshtein_distance#OCaml *)
let levenshtein_distance s t =
  let m = String.length s
  and n = String.length t in
  (* for all i and j, d.(i).(j) will hold the Levenshtein distance between the
     first i characters of s and the first j characters of t *)
  let d = Array.make_matrix ~dimx:(m + 1) ~dimy:(n + 1) 0 in
  for i = 0 to m do
    (* the distance of any first string to an empty second string *)
    d.(i).(0) <- i
  done;
  for j = 0 to n do
    (* the distance of any second string to an empty first string *)
    d.(0).(j) <- j
  done;
  for j = 1 to n do
    for i = 1 to m do
      if s.[i - 1] = t.[j - 1]
      then d.(i).(j) <- d.(i - 1).(j - 1) (* no operation required *)
      else
        d.(i).(j)
        <- min
             (d.(i - 1).(j) + 1) (* a deletion *)
             (min
                (d.(i).(j - 1) + 1) (* an insertion *)
                (d.(i - 1).(j - 1) + 1) (* a substitution *))
    done
  done;
  d.(m).(n)
;;

let did_you_mean s ~candidates =
  let candidates =
    List.filter candidates ~f:(fun candidate ->
      let distance = levenshtein_distance s candidate in
      0 < distance && distance < 3)
  in
  match candidates with
  | [] -> []
  | l -> [ Pp.textf "did you mean %s?" (String.enumerate_or l) ]
;;

let to_string t =
  let full_error = Format.asprintf "%a" Pp.to_fmt (pp { t with loc = None }) in
  match String.drop_prefix ~prefix:"Error:" full_error with
  | None -> full_error
  | Some error -> String.trim error
;;

let is_loc_none loc =
  match loc with
  | None -> true
  | Some loc -> loc = Loc0.none
;;

let has_embedded_location msg = msg.has_embedded_location
let has_location msg = (not (is_loc_none msg.loc)) || has_embedded_location msg
let needs_stack_trace msg = msg.needs_stack_trace

let command cmd =
  (* CR-someday rgrinberg: this should be its own tag, but that might bring
     some backward compat issues with rpc. *)
  Pp.concat
    [ Pp.verbatim "'"
    ; Pp.tag (Style.Ansi_styles [ `Underline ]) @@ Pp.verbatim cmd
    ; Pp.verbatim "'"
    ]
;;

let aligned_message ~left:(left_tag, left_string) ~right =
  let open Pp.O in
  let left_padded = Printf.sprintf "%12s" left_string in
  Pp.tag left_tag (Pp.verbatim left_padded) ++ Pp.char ' ' ++ right
;;
