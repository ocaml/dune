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

type source =
  | Known of Copy_line_directive.link option Memo.t
  | Dynamic of Copy_line_directive.link option Action_builder.t

type sources = source Path.Build.Map.t

let sources ~targets = function
  | [] -> Path.Build.Map.empty
  | copies ->
    let by_target =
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
    in
    let find dst origins = Option.join (Path.Build.Map.find origins dst) in
    let source =
      if List.for_all copies ~f:(fun (copy : Copy_line_directive.copy) -> copy.known)
      then (
        let paths =
          Memo.lazy_ ~name:"copy origins" (fun () ->
            Memo.map (Action_builder.evaluate_and_collect_deps by_target) ~f:fst)
        in
        fun dst -> Known (Memo.map (Memo.Lazy.force paths) ~f:(find dst)))
      else (
        let paths = Action_builder.memoize "dynamic copy origins" by_target in
        fun dst -> Dynamic (Action_builder.map paths ~f:(find dst)))
    in
    Targets.Validated.fold
      targets
      ~init:Path.Build.Map.empty
      ~dir:(fun _ acc -> acc)
      ~file:(fun dst acc -> Path.Build.Map.set acc dst (source dst))
;;
