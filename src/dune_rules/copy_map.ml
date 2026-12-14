open Import
open Memo.O

type origin =
  | Link of Copy_line_directive.link
  | Deferred of Path.Build.t

type t = (Path.Build.t * origin) list
type lookup = Path.Build.t -> origin option Memo.t

let collect =
  let rec visit find ((seen, edges) as acc) dst =
    if Path.Build.Set.mem seen dst
    then Memo.return acc
    else (
      let seen = Path.Build.Set.add seen dst in
      let* origin = find dst in
      match origin with
      | None -> Memo.return (seen, edges)
      | Some origin ->
        (* A fallback rule is inactive if its target exists in the source tree. *)
        let* rule = Load_rules.get_rule dst in
        (match rule with
         | None -> Memo.return (seen, edges)
         | Some _ ->
           let acc = seen, (dst, origin) :: edges in
           (match origin with
            | Link (_, src) -> visit find acc src
            | Deferred _ -> Memo.return acc)))
  in
  fun ~roots ~find ->
    let+ _, edges =
      Memo.List.fold_left roots ~init:(Path.Build.Set.empty, []) ~f:(visit find)
    in
    edges
;;

type sources = origin option Memo.t Path.Build.Map.t

module Persist = Dune_util.Persistent.Make (struct
    type nonrec t = t

    let name = "merlin-copies"
    let sharing = false
    let version = 1
    let repr = Repr.view Repr.string ~to_:(fun _ -> "Merlin copy origins")
  end)

let metadata_file ~dir ~(rule : Rule_conf.t) target =
  (* Changing the rule must not pick up a previous rule's mappings if
     only the Merlin configuration is rebuilt. *)
  let binding =
    Repr.view
      Repr.(pair (option string) (list Dep_conf.repr))
      ~to_:(function
        | Bindings.Unnamed dep -> None, [ dep ]
        | Named (name, deps) -> Some name, deps)
  in
  let digest =
    Digest.repr
      Repr.(pair Path.Build.repr (pair Dune_lang.Action.repr (list binding)))
      (target, (Dune_lang.Action.remove_locs (snd rule.action), rule.deps))
  in
  Path.Build.relative (Path.Build.relative dir ".merlin-copies") (Digest.to_string digest)
;;

let resolve ~targets copies =
  let open Action_builder.O in
  let+ copies =
    Action_builder.List.map
      copies
      ~f:(fun ({ src; dst; kind; _ } : Copy_line_directive.copy) ->
        let+ src
        and+ dst in
        kind, src, dst)
  in
  Copy_line_directive.origins ~targets copies
  |> Path.Build.Map.map ~f:(Option.map ~f:(fun link -> Link link))
;;

let by_target targets f =
  Targets.Validated.fold
    targets
    ~init:Path.Build.Map.empty
    ~dir:(fun _ acc -> acc)
    ~file:(fun dst acc -> Path.Build.Map.set acc dst (f dst))
;;

let prepare sctx ~dir ~rule ~find (action : _ Action_builder.With_targets.t) copies =
  if List.is_empty copies || not (Context.merlin (Super_context.context sctx))
  then action, fun _ -> Memo.return Path.Build.Map.empty
  else if List.for_all copies ~f:(fun (c : Copy_line_directive.copy) -> c.known)
  then (
    let sources targets =
      let paths =
        Memo.lazy_ ~name:"copy origins" (fun () ->
          Memo.map
            (Action_builder.evaluate_and_collect_deps (resolve ~targets copies))
            ~f:fst)
      in
      Memo.return
        (by_target targets (fun dst ->
           let+ paths = Memo.Lazy.force paths in
           Option.join (Path.Build.Map.find paths dst)))
    in
    action, sources)
  else (
    match Targets.head action.targets with
    | None -> action, fun _ -> Memo.return Path.Build.Map.empty
    | Some target ->
      let file = metadata_file ~dir ~rule target in
      (* The producer, not the configuration, needs the dynamic inputs.
         Keep the metadata out of the user's targets and sandbox. *)
      let build =
        let open Action_builder.O in
        Action_builder.record_success (Build_system.build_file (Path.build file))
        >>> action.build
      in
      let sources targets =
        let contents =
          let open Action_builder.O in
          let* origins = resolve ~targets copies in
          let find dst =
            match Path.Build.Map.find origins dst with
            | None -> find dst
            | Some origin -> Memo.return origin
          in
          let+ edges =
            Action_builder.of_memo (collect ~roots:(Path.Build.Map.keys origins) ~find)
          in
          Persist.to_string edges
        in
        let+ () =
          Super_context.add_rule sctx ~dir (Action_builder.write_file_dyn file contents)
        in
        by_target targets (fun _ -> Memo.return (Some (Deferred file)))
      in
      { action with build }, sources)
;;

let destinations edges =
  let files = Path.Build.Table.create 8 in
  let load file =
    Path.Build.Table.find_or_add files file ~f:(fun file ->
      match Persist.load (Path.build file) with
      | None -> Path.Build.Map.empty
      | Some edges -> Path.Build.Map.of_list_exn edges)
  in
  (* A dynamic rule can have unrelated outputs. Only follow the requested
     destination and its ancestors, not all entries in its metadata. *)
  let rec visit local ((seen, index) as acc) (dst, origin) =
    if Path.Build.Set.mem seen dst
    then acc
    else (
      match origin with
      | Deferred file ->
        let local = load file in
        (match Path.Build.Map.find local dst with
         | Some (Link _ as link) -> visit local acc (dst, link)
         | None | Some (Deferred _) -> acc)
      | Link (kind, src) ->
        let index =
          match kind with
          | Copy -> Path.Build.Map.add_multi index src dst
          | Fallback -> index
        in
        let acc = Path.Build.Set.add seen dst, index in
        (match Path.Build.Map.find local src with
         | None -> acc
         | Some origin -> visit local acc (src, origin)))
  in
  let _, index =
    List.fold_left
      edges
      ~init:(Path.Build.Set.empty, Path.Build.Map.empty)
      ~f:(visit Path.Build.Map.empty)
  in
  Path.Build.Map.map index ~f:(List.sort ~compare:Path.Build.compare)
;;
