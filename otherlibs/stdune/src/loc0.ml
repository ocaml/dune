module Position = Lexbuf.Position

type t =
  | No_loc
  | In_file of string
  | Lexbuf_loc of Lexbuf.Loc.t
  | Same_file of
      { pos_fname : string
      ; start : Compact_position.t
      ; stop : Compact_position.t
      }
  | Same_line of
      { pos_fname : string
      ; loc : Compact_position.Same_line_loc.t
      }

open Lexbuf.Loc

let to_lexbuf_loc = function
  | No_loc -> Lexbuf.Loc.none
  | Lexbuf_loc loc -> loc
  | In_file fname -> Lexbuf.Loc.in_file ~fname
  | Same_file { pos_fname; start; stop } ->
    let start = Compact_position.to_position start ~fname:pos_fname in
    let stop = Compact_position.to_position stop ~fname:pos_fname in
    { Lexbuf.Loc.start; stop }
  | Same_line { pos_fname; loc } ->
    Compact_position.Same_line_loc.to_loc loc ~fname:pos_fname
;;

let in_file ~fname = In_file fname

let of_lexbuf_loc loc =
  if Lexbuf.Loc.(equal none loc)
  then No_loc
  else if Lexbuf.Loc.is_file_only loc
  then In_file loc.start.pos_fname
  else (
    let pos_fname = loc.start.pos_fname in
    match Compact_position.of_loc loc with
    | Same_line loc -> Same_line { pos_fname; loc }
    | Loc { start; stop } -> Same_file { pos_fname; start; stop }
    | Loc_does_not_fit -> Lexbuf_loc loc)
;;

let start = function
  | No_loc -> Lexbuf.Loc.none.start
  | Lexbuf_loc loc -> loc.start
  | In_file fname -> Position.in_file ~fname
  | Same_file { pos_fname; start; stop = _ } ->
    Compact_position.to_position start ~fname:pos_fname
  | Same_line { pos_fname; loc } ->
    Compact_position.Same_line_loc.start loc ~fname:pos_fname
;;

let stop = function
  | No_loc -> Lexbuf.Loc.none.stop
  | Lexbuf_loc loc -> loc.stop
  | In_file fname -> Position.in_file ~fname
  | Same_file { pos_fname; stop; start = _ } ->
    Compact_position.to_position stop ~fname:pos_fname
  | Same_line { pos_fname; loc } ->
    Compact_position.Same_line_loc.stop loc ~fname:pos_fname
;;

let compare a b =
  if a == b
  then Ordering.Eq
  else (
    match a, b with
    | No_loc, No_loc -> Eq
    | No_loc, _ -> Lt
    | _, No_loc -> Gt
    | In_file a, In_file b -> Ordering.of_int (Stdlib.String.compare a b)
    | In_file _, _ -> Lt
    | _, In_file _ -> Gt
    | Lexbuf_loc a, Lexbuf_loc b -> Lexbuf.Loc.compare a b
    | Lexbuf_loc _, _ -> Lt
    | _, Lexbuf_loc _ -> Gt
    | ( Same_file { pos_fname = f1; start = s1; stop = e1 }
      , Same_file { pos_fname = f2; start = s2; stop = e2 } ) ->
      let open Ordering.O in
      let= () = Ordering.of_int (Stdlib.String.compare f1 f2) in
      let= () = Compact_position.compare s1 s2 in
      Compact_position.compare e1 e2
    | Same_file _, _ -> Lt
    | _, Same_file _ -> Gt
    | Same_line { pos_fname = f1; loc = l1 }, Same_line { pos_fname = f2; loc = l2 } ->
      let open Ordering.O in
      let= () = Ordering.of_int (Stdlib.String.compare f1 f2) in
      Compact_position.Same_line_loc.compare l1 l2)
;;

let equal a b =
  a == b
  ||
  match a, b with
  | No_loc, No_loc -> true
  | In_file a, In_file b -> Stdlib.String.equal a b
  | Lexbuf_loc a, Lexbuf_loc b -> Lexbuf.Loc.equal a b
  | ( Same_file { pos_fname = f1; start = s1; stop = e1 }
    , Same_file { pos_fname = f2; start = s2; stop = e2 } ) ->
    Stdlib.String.equal f1 f2
    && Compact_position.equal s1 s2
    && Compact_position.equal e1 e2
  | Same_line { pos_fname = f1; loc = l1 }, Same_line { pos_fname = f2; loc = l2 } ->
    Stdlib.String.equal f1 f2 && Compact_position.Same_line_loc.equal l1 l2
  | (No_loc | In_file _ | Lexbuf_loc _ | Same_file _ | Same_line _), _ -> false
;;

let hash = function
  | No_loc -> 0
  | In_file fname -> Stdlib.Hashtbl.seeded_hash 1 fname
  | Lexbuf_loc loc -> Stdlib.Hashtbl.seeded_hash 2 (Lexbuf.Loc.hash loc)
  | Same_file { pos_fname; start; stop } ->
    let h = Stdlib.Hashtbl.seeded_hash 3 pos_fname in
    let h = Stdlib.Hashtbl.seeded_hash h (Compact_position.hash start) in
    Stdlib.Hashtbl.seeded_hash h (Compact_position.hash stop)
  | Same_line { pos_fname; loc } ->
    let h = Stdlib.Hashtbl.seeded_hash 4 pos_fname in
    Stdlib.Hashtbl.seeded_hash h (Compact_position.Same_line_loc.hash loc)
;;

let none = No_loc

let is_none = function
  | No_loc -> true
  | _ -> false
;;

let to_dyn t = Lexbuf.Loc.to_dyn (to_lexbuf_loc t)
let set_stop t stop = of_lexbuf_loc { (to_lexbuf_loc t) with stop }
let set_start t start = of_lexbuf_loc { (to_lexbuf_loc t) with start }
let create ~start ~stop = of_lexbuf_loc { start; stop }
let map_pos t ~f = to_lexbuf_loc t |> Lexbuf.Loc.map_pos ~f |> of_lexbuf_loc

let set_start_to_stop = function
  | (No_loc | In_file _) as t -> t
  | Lexbuf_loc loc -> of_lexbuf_loc { loc with start = loc.stop }
  | Same_file t -> Same_file { t with start = t.stop }
  | Same_line t ->
    let loc = Compact_position.Same_line_loc.set_start_to_stop t.loc in
    Same_line { t with loc }
;;

let start_pos_cnum = function
  | No_loc | In_file _ -> Lexbuf.Loc.none.start.pos_cnum
  | Lexbuf_loc loc -> loc.start.pos_cnum
  | Same_file t -> Compact_position.cnum t.start
  | Same_line t -> Compact_position.Same_line_loc.start_cnum t.loc
;;

let stop_pos_cnum = function
  | No_loc | In_file _ -> Lexbuf.Loc.none.stop.pos_cnum
  | Lexbuf_loc loc -> loc.stop.pos_cnum
  | Same_file t -> Compact_position.cnum t.stop
  | Same_line t -> Compact_position.Same_line_loc.stop_cnum t.loc
;;
