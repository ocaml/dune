open Import

type t0 =
  | Empty
  | Universal
  | Nontrivial of nontrivial

and nontrivial =
  { default : bool
  ; here : bool
  ; exceptions : t0 Filename.Map.t
  }

type _ t = t0

let here = function
  | Empty -> false
  | Universal -> true
  | Nontrivial t -> t.here
;;

let default = function
  | Empty -> false
  | Universal -> true
  | Nontrivial t -> t.default
;;

let exceptions = function
  | Empty | Universal -> Filename.Map.empty
  | Nontrivial t -> t.exceptions
;;

let empty = Empty
let universal = Universal

let trivial = function
  | false -> Empty
  | true -> Universal
;;

let create ~default ~here ~exceptions =
  if Filename.Map.is_empty exceptions && here = default
  then trivial default
  else Nontrivial { here; default; exceptions }
;;

let merge_exceptions a b ~default ~f =
  Filename.Map.merge a.exceptions b.exceptions ~f:(fun _ x y ->
    let x = Option.value x ~default:(trivial a.default) in
    let y = Option.value y ~default:(trivial b.default) in
    match default, f x y with
    | false, Empty | true, Universal -> None
    | _, res -> Some res)
;;

let merge_nontrivial a b ~f_one ~f_set =
  let default = f_one a.default b.default in
  create
    ~here:(f_one a.here b.here)
    ~default
    ~exceptions:(merge_exceptions a b ~default ~f:f_set)
[@@inline always]
;;

let rec union x y =
  match x, y with
  | Empty, v | v, Empty -> v
  | Universal, _ | _, Universal -> Universal
  | Nontrivial x, Nontrivial y -> merge_nontrivial x y ~f_one:( || ) ~f_set:union
;;

let rec inter x y =
  match x, y with
  | Universal, v | v, Universal -> v
  | Empty, _ | _, Empty -> Empty
  | Nontrivial x, Nontrivial y -> merge_nontrivial x y ~f_one:( && ) ~f_set:inter
;;

let rec negate x =
  match x with
  | Universal -> Empty
  | Empty -> Universal
  | Nontrivial { here; default; exceptions } ->
    Nontrivial
      { here = not here
      ; default = not default
      ; exceptions = Filename.Map.map exceptions ~f:negate
      }
;;

let rec mem t dir =
  match t with
  | Empty -> false
  | Universal -> true
  | Nontrivial { here; default; exceptions } ->
    (match dir with
     | [] -> here
     | child :: rest ->
       (match Filename.Map.find exceptions child with
        | None -> default
        | Some t -> mem t rest))
;;

let mem t dir = mem t (Path.Local_gen.explode dir)

let descend t child =
  match t with
  | Empty -> Empty
  | Universal -> Universal
  | Nontrivial { here = _; default; exceptions } ->
    (match Filename.Map.find exceptions child with
     | None -> trivial default
     | Some t -> t)
;;

let union_all = List.fold_left ~init:empty ~f:union

let of_subtree_gen =
  let rec loop subtree = function
    | [] -> subtree
    | component :: rest ->
      create
        ~here:false
        ~default:false
        ~exceptions:(Filename.Map.singleton component (loop subtree rest))
  in
  loop
;;

let just_the_root =
  Nontrivial { here = true; default = false; exceptions = Filename.Map.empty }
;;

let of_subdirs s =
  if Filename.Set.is_empty s
  then Empty
  else
    Nontrivial
      { here = false
      ; default = false
      ; exceptions = Filename.Set.to_map s ~f:(fun _ -> just_the_root)
      }
;;

let subtree' = of_subtree_gen universal
let singleton' = of_subtree_gen just_the_root
let subtree p = subtree' (Path.Local_gen.explode p)
let singleton p = singleton' (Path.Local_gen.explode p)

let rec is_subset t ~of_ =
  match t, of_ with
  | _, Universal | Empty, _ -> true
  | Universal, _ | _, Empty -> false
  | Nontrivial x, Nontrivial y ->
    ((not x.here) || y.here)
    &&
      (match x.default, y.default with
      | true, false -> false
      | false, false -> Filename.Map.is_subset x.exceptions ~of_:y.exceptions ~f:is_subset
      | false, true ->
        Filename.Map.for_alli x.exceptions ~f:(fun k tx ->
          match Filename.Map.find y.exceptions k with
          | None -> true
          | Some ty -> is_subset tx ~of_:ty)
      | true, true ->
        Filename.Map.is_subset y.exceptions ~of_:x.exceptions ~f:(fun ty ~of_:tx ->
          is_subset tx ~of_:ty))
;;

let rec to_dyn =
  let open Dyn in
  function
  | Empty -> variant "Empty" []
  | Universal -> variant "Universal" []
  | Nontrivial { here; default; exceptions } ->
    let open Dyn in
    List
      (((match here with
         | true -> [ ".", String "true" ]
         | false -> [])
        @ Filename.Map.to_list_map exceptions ~f:(fun s t ->
          Filename.to_string s, to_dyn t)
        @
        match default with
        | false -> []
        | true -> [ "*", String "Universal" ])
       |> List.map ~f:(fun (k, v) -> List [ String k; v ]))
;;

let forget_root t = t

type toplevel_subdirs =
  | Infinite
  | Finite of Filename.Set.t

let toplevel_subdirs t =
  match t with
  | Universal -> Infinite
  | Empty -> Finite Filename.Set.empty
  | Nontrivial t ->
    if t.default then Infinite else Finite (Filename.Set.of_keys t.exceptions)
;;

let%expect_test "is_subset with default = true" =
  let p s = Path.Local.of_string s in
  let a = singleton (p "a") in
  let b = singleton (p "b") in
  let not_a = negate a in
  let not_b = negate b in
  let not_ab = negate (union a b) in
  Printf.printf "a <= ~b: %b\n" (is_subset a ~of_:not_b);
  Printf.printf "~a <= ~{a,b}: %b\n" (is_subset not_a ~of_:not_ab);
  Printf.printf "~{a,b} <= ~a: %b\n" (is_subset not_ab ~of_:not_a);
  [%expect
    {|
    a <= ~b: true
    ~a <= ~{a,b}: false
    ~{a,b} <= ~a: true
    |}]
;;
