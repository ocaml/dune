open Import
module Id = Id.Make ()

module Dir_rules = struct
  module Alias_spec = struct
    type item =
      | Deps of unit Action_builder.t
      | Action of Rule.Anonymous_action.t

    type t = { expansions : (Loc.t * item) Appendable_list.t } [@@unboxed]

    let singleton loc item = { expansions = Appendable_list.singleton (loc, item) }
    let union x y = { expansions = Appendable_list.( @ ) x.expansions y.expansions }
    let to_list t = Appendable_list.to_list_rev t.expansions
  end

  type alias =
    { name : Alias.Name.t
    ; spec : Alias_spec.t
    }

  type data =
    | Rule of Rule.t
    | Alias of alias

  type t = data Id.Map.t

  let dyn_of_data = function
    | Rule rule ->
      Dyn.Variant ("Rule", [ Record [ "targets", Targets.Validated.to_dyn rule.targets ] ])
    | Alias alias ->
      Dyn.Variant ("Alias", [ Record [ "name", Alias.Name.to_dyn alias.name ] ])
  ;;

  let to_dyn t = Dyn.(list dyn_of_data) (Id.Map.values t)

  type ready =
    { rules : Rule.t list
    ; aliases : Alias_spec.t Alias.Name.Map.t
    }

  let consume t =
    let rules, aliases =
      Id.Map.values t
      |> List.partition_map ~f:(function
        | Rule rule -> Left rule
        | Alias { name; spec } -> Right (name, spec))
    in
    let aliases =
      let add_item what = function
        | None -> Some what
        | Some base -> Some (Alias_spec.union what base)
      in
      (* This accumulates the aliases in reverse order, but there's another
         reversal whenever the expansion is inspected. The order doesn't really
         matter, but it does change the tests. So it's nice to maintain it if
         possible *)
      List.fold_left aliases ~init:Alias.Name.Map.empty ~f:(fun acc (name, item) ->
        Alias.Name.Map.update acc name ~f:(add_item item))
    in
    { rules; aliases }
  ;;

  let empty = Id.Map.empty
  let union_map a b ~f = Id.Map.union a b ~f:(fun _key a b -> Some (f a b))

  let union a b =
    if a == b
    then a
    else
      union_map a b ~f:(fun a b ->
        assert (a == b);
        a)
  ;;

  let singleton (data : data) =
    let id = Id.gen () in
    Id.Map.singleton id data
  ;;

  let add t data =
    let id = Id.gen () in
    Id.Map.set t id data
  ;;

  let is_empty = Id.Map.is_empty

  module Nonempty : sig
    type maybe_empty = t
    type t = private maybe_empty

    val create : maybe_empty -> t option
    val to_dyn : t -> Dyn.t
    val union : t -> t -> t
    val singleton : data -> t
    val add : t -> data -> t
  end = struct
    type maybe_empty = t
    type nonrec t = t

    let to_dyn = to_dyn
    let create t = if is_empty t then None else Some t
    let union = union
    let singleton = singleton
    let add = add
  end
end

module T = struct
  type t =
    { by_dir : Dir_rules.Nonempty.t Path.Build.Map.t
    ; directory_targets : Loc.t Path.Build.Map.t
    }

  let empty = { by_dir = Path.Build.Map.empty; directory_targets = Path.Build.Map.empty }
  let union_map a b ~f = Path.Build.Map.union a b ~f:(fun _key a b -> Some (f a b))

  let union_directory_targets a b =
    if Path.Build.Map.is_empty a
    then b
    else if Path.Build.Map.is_empty b
    then a
    else Path.Build.Map.union a b ~f:(fun _key loc _ -> Some loc)
  ;;

  let union a b =
    if a == b
    then a
    else
      { by_dir = union_map a.by_dir b.by_dir ~f:Dir_rules.Nonempty.union
      ; directory_targets =
          union_directory_targets a.directory_targets b.directory_targets
      }
  ;;

  let name = "Rules"
end

include T

let to_dyn t = Path.Build.Map.to_dyn Dir_rules.Nonempty.to_dyn t.by_dir

let add_rule_directory_targets (rule : Rule.t) acc =
  if Filename.Set.is_empty rule.targets.dirs
  then acc
  else
    Filename.Set.fold ~init:acc rule.targets.dirs ~f:(fun target acc ->
      let target = Path.Build.relative_fname rule.targets.root target in
      Path.Build.Map.update acc target ~f:(function
        | None -> Some (Rule.loc rule)
        | Some loc -> Some loc))
;;

let singleton_rule (rule : Rule.t) =
  let dir = rule.targets.root in
  { by_dir = Path.Build.Map.singleton dir (Dir_rules.Nonempty.singleton (Rule rule))
  ; directory_targets = add_rule_directory_targets rule Path.Build.Map.empty
  }
;;

let implicit_output = Memo.Implicit_output.add (module T)

let produce rules =
  if Path.Build.Map.is_empty rules.by_dir
  then Memo.return ()
  else Memo.Implicit_output.produce implicit_output rules
;;

module Produce = struct
  let rule rule = produce (singleton_rule rule)

  module Alias = struct
    type t = Alias.t

    let alias t spec =
      produce
        (let dir = Alias.dir t in
         let name = Alias.name t in
         { by_dir =
             Path.Build.Map.singleton
               dir
               (Dir_rules.Nonempty.singleton (Alias { name; spec }))
         ; directory_targets = Path.Build.Map.empty
         })
    ;;

    let add_deps t ?(loc = Loc.none) expansion =
      alias t (Dir_rules.Alias_spec.singleton loc (Dir_rules.Alias_spec.Deps expansion))
    ;;

    (* All aliases in [ts] are expected to share a directory: the shared
       anonymous action is created in the representative's directory. *)
    let add_action ts ~loc action =
      let representative =
        match ts with
        | [] -> Code_error.raise "Rules.Produce.Alias.add_action: empty list" []
        | r :: _ -> r
      in
      let anon = Rule.Anonymous_action.make ~loc ~dir:(Alias.dir representative) action in
      Memo.parallel_iter ts ~f:(fun t ->
        alias t (Dir_rules.Alias_spec.singleton loc (Dir_rules.Alias_spec.Action anon)))
    ;;
  end
end

let of_dir_rules ~dir rules =
  match Dir_rules.Nonempty.create rules with
  | None -> empty
  | Some rules ->
    let directory_targets =
      Id.Map.fold
        (rules :> Dir_rules.t)
        ~init:Path.Build.Map.empty
        ~f:(fun data acc ->
          match data with
          | Alias _ -> acc
          | Rule rule -> add_rule_directory_targets rule acc)
    in
    { by_dir = Path.Build.Map.singleton dir rules; directory_targets }
;;

let of_rules rules =
  List.fold_left rules ~init:empty ~f:(fun { by_dir; directory_targets } rule ->
    let by_dir =
      Path.Build.Map.update by_dir rule.Rule.targets.root ~f:(function
        | None -> Some (Dir_rules.Nonempty.singleton (Rule rule))
        | Some acc -> Some (Dir_rules.Nonempty.add acc (Rule rule)))
    in
    let directory_targets = add_rule_directory_targets rule directory_targets in
    { by_dir; directory_targets })
;;

let directory_targets (rules : t) = rules.directory_targets

let collect f =
  let open Memo.O in
  let+ result, out = Memo.Implicit_output.collect implicit_output f in
  result, Option.value out ~default:T.empty
;;

let collect_unit f =
  let open Memo.O in
  let+ (), rules = collect f in
  rules
;;

let to_map x =
  (x.by_dir : Dir_rules.Nonempty.t Path.Build.Map.t :> Dir_rules.t Path.Build.Map.t)
;;

let find t p =
  match Path.Build.Map.find t.by_dir p with
  | Some dir_rules -> (dir_rules : Dir_rules.Nonempty.t :> Dir_rules.t)
  | None -> Dir_rules.empty
;;

let prefix_rules prefix ~f =
  let open Memo.O in
  let* res, rules = collect f in
  let by_dir =
    Path.Build.Map.map rules.by_dir ~f:(fun dir_rules ->
      Id.Map.to_list (dir_rules : Dir_rules.Nonempty.t :> Dir_rules.t)
      |> Id.Map.of_list_map_exn ~f:(fun (id, data) ->
        match (data : Dir_rules.data) with
        | Alias _ -> id, data
        | Rule rule ->
          let action =
            let open Action_builder.O in
            prefix >>> rule.action
          in
          Id.gen (), Dir_rules.Rule (Rule.set_action rule action))
      |> Dir_rules.Nonempty.create
      |> Option.value_exn)
  in
  let+ () = produce { rules with by_dir } in
  res
;;
