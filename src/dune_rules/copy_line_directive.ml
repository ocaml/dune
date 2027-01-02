open Import

module DB = struct
  (* Merlin reads the last snapshot published by the build process. *)
  module Persistent = Dune_util.Persistent.Make (struct
      type nonrec t = Path.Build.t Path.Build.Table.t

      let name = "COPY-LINE-DIRECTIVE-MAP"
      let sharing = true
      let version = 5
      let repr = Repr.abstract (Path.Build.Table.to_dyn Path.Build.to_dyn)
    end)

  let needs_dumping = ref false
  let file = Path.relative Path.build_dir ".copy-db"

  (* Only the build process keeps the table between actions. *)
  let t =
    lazy
      (match Persistent.load file with
       | None -> Path.Build.Table.create 128
       | Some t -> t)
  ;;

  let dump () =
    if !needs_dumping && Path.build_dir_exists ()
    then (
      match Persistent.dump file (Lazy.force t) with
      | () -> needs_dumping := false
      | exception (Sys_error _ | Unix.Unix_error _) ->
        (* Editor metadata must not fail a build. Retry at the next flush. *)
        ())
  ;;

  let () = At_exit.at_exit_ignore Dune_trace.at_exit dump

  (* Goals in the same watch build share the copy database. Wait for all of
     them: an unsandboxed rule may still be writing its targets. *)
  let active_watch_goals = ref 0

  let with_watch_build f =
    let run () =
      incr active_watch_goals;
      Memo.run (f ())
    in
    let finally () =
      decr active_watch_goals;
      if !active_watch_goals = 0
      then (
        (* A restart can recreate an interrupted rule's targets before the
           rule finishes. Leave the mappings pending for the next run. *)
        match Process.Build.get () with
        | Some build when Fiber.Cancel.fired (Process.Build.cancellation build) -> ()
        | None | Some _ -> dump ())
    in
    Fiber.finalize_now run ~finally |> Memo.of_reproducible_fiber
  ;;

  let load_destinations () =
    match Persistent.load file with
    | exception (Sys_error _ | Unix.Unix_error _) -> Path.Build.Map.empty
    | None -> Path.Build.Map.empty
    | Some table ->
      Path.Build.Table.foldi table ~init:Path.Build.Map.empty ~f:(fun dst src acc ->
        Path.Build.Map.add_multi acc src dst)
      |> Path.Build.Map.map ~f:(List.sort ~compare:Path.Build.compare)
  ;;

  let update readers ~src ~dst =
    let t = Lazy.force t in
    let link ~src ~dst =
      needs_dumping := true;
      Path.Build.Table.set t dst src;
      if Path.Build.Table.mem t src then Table.Multi.cons readers src dst
    in
    (* Preserve the old source of [dst] for earlier copies, unless they
       have since been overwritten themselves. *)
    (match Table.find readers dst with
     | None -> ()
     | Some copies ->
       Table.remove readers dst;
       let previous = Path.Build.Table.find_exn t dst in
       List.iter copies ~f:(fun copy ->
         match Path.Build.Table.find t copy with
         | Some path when Path.Build.equal path dst -> link ~src:previous ~dst:copy
         | None | Some _ -> ()));
    match src with
    | None ->
      if Path.Build.Table.mem t dst
      then (
        needs_dumping := true;
        Path.Build.Table.remove t dst)
    | Some src ->
      let _, src = Path.Build.split_sandbox_root src in
      link ~src ~dst
  ;;

  let is_target { Targets.Validated.root; files; dirs } path =
    (Path.Build.equal (Path.Build.parent_exn path) root
     && Filename.Set.mem files (Path.Build.basename path))
    || Filename.Set.exists dirs ~f:(fun dir ->
      Path.Build.is_descendant path ~of_:(Path.Build.relative_fname root dir))
  ;;

  (* Watch builds can reuse sandbox paths or rebuild a source without
     rebuilding its readers. *)
  let build_copies =
    let current = ref None in
    fun () ->
      let run = Option.map (Process.Build.get ()) ~f:Process.Build.run_id in
      match !current with
      | Some (id, t) when Option.equal Dune_engine.Run_id.equal id run -> t
      | _ ->
        let t = Path.Build.Table.create 16, Table.create (module Path.Build) 16 in
        current := Some (run, t);
        t
  ;;

  let record { Action.metadata; _ } ~src ~dst =
    let temps, readers = build_copies () in
    match Path.Build.split_sandbox_root dst, metadata.purpose with
    | (Some _, path), Build_job (Some targets) ->
      let src =
        Option.map src ~f:(fun src ->
          Path.Build.Table.find temps src |> Option.value ~default:src)
      in
      if is_target targets path
      then update readers ~src ~dst:path
      else (
        match src with
        | None -> Path.Build.Table.remove temps dst
        | Some src -> Path.Build.Table.set temps dst src)
    | (_, dst), _ -> update readers ~src ~dst
  ;;
end

let line_directive src =
  let fn = Path.drop_optional_build_context_maybe_sandboxed src |> Path.to_string in
  let directive = if Foreign_language.has_foreign_extension ~fn then "line" else "" in
  sprintf "#%s 1 %S" directive fn
;;

let is_line_directive line =
  let matches fmt = Result.is_ok (Scanf.sscanf line fmt Fun.id) in
  matches "# 1 %S%!" || matches "#line 1 %S%!"
;;

(* Nested copies keep their directives at the start of the final file, even
   when a temporary intermediate no longer exists. Ignore the rest of the file. *)
let has_directive ~src ~dst =
  let path = Path.build dst in
  match Path.Untracked.stat path with
  | Ok { st_kind = S_REG; _ } ->
    let expected = line_directive (Path.build src) in
    let read ic =
      (* Bound the size of one directive, not the depth of the copy chain. *)
      let buf = Buffer.create 128 in
      let rec loop () =
        match input_char ic with
        | '\n' ->
          let line = String.drop_suffix_if_exists (Buffer.contents buf) ~suffix:"\r" in
          Buffer.clear buf;
          String.equal line expected
          || ((String.is_empty (String.trim line) || is_line_directive line) && loop ())
        | c ->
          Buffer.add_char buf c;
          Buffer.length buf < 8192 && loop ()
      in
      try loop () with
      | End_of_file | Sys_error _ | Unix.Unix_error _ -> false
    in
    Result.value (Io.with_file_in path ~f:read) ~default:false
  | Ok _ | Error _ -> false
;;

module Spec = struct
  type merlin =
    | Yes
    | No

  let bool_of_merlin = function
    | Yes -> true
    | No -> false
  ;;

  type ('path, 'target) t = 'path * 'target * merlin

  let name = "copy-line-directive"
  let version = 4
  let runs_process = false
  let can_run_in_action_runner = false
  let bimap (src, dst, merlin) f g = f src, g dst, merlin
  let is_useful_to_memoize = true

  let encode (src, dst, merlin) path target : Sexp.t =
    List [ path src; target dst; Atom (Bool.to_string (bool_of_merlin merlin)) ]
  ;;

  let action (src, dst, merlin) ~ectx ~eenv:_ =
    Io.with_file_in_exn src ~f:(fun ic ->
      Path.build dst
      |> Io.with_file_out ~f:(fun oc ->
        output_string oc (line_directive src);
        output_char oc '\n';
        Io.copy_channels ic oc));
    (match merlin, src with
     | Yes, In_build_dir src -> DB.record ectx ~src:(Some src) ~dst
     | No, _ | Yes, (External _ | In_source_tree _) -> ());
    Fiber.return ()
  ;;
end

module A = Action_ext.Make (Spec)

module Forget = Action_ext.Make (struct
    type ('path, 'target) t = 'target

    let name = "forget-copy-line-directive"
    let version = 1
    let runs_process = false
    let can_run_in_action_runner = false
    let is_useful_to_memoize = false
    let bimap dst _ target = target dst
    let encode dst _ target = target dst

    let action dst ~ectx ~eenv:_ =
      DB.record ectx ~src:None ~dst;
      Fiber.return ()
    ;;
  end)

let forget = Forget.action

let action (context : Context.t) ~src ~dst =
  A.action (src, dst, if Context.merlin context then Spec.Yes else No)
  |> Action.Full.make ~sandbox:Sandbox_config.no_special_requirements
;;

let builder context ~src ~dst =
  let open Action_builder.O in
  Action_builder.with_file_targets
    ~file_targets:[ dst ]
    (Action_builder.path src >>> Action_builder.return (action context ~src ~dst))
;;
