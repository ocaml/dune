open Import

let line_directive src =
  let fn = Path.drop_optional_build_context_maybe_sandboxed src |> Path.to_string in
  let directive = if Foreign_language.has_foreign_extension ~fn then "line" else "" in
  sprintf "#%s 1 %S\n" directive fn
;;

module Spec = struct
  type ('path, 'target) t =
    { src : 'path
    ; dst : 'target
    ; merlin : bool
    }

  let name = "copy-line-directive"
  let version = 4
  let runs_process = false
  let can_run_in_action_runner = false
  let bimap { src; dst; merlin } f g = { src = f src; dst = g dst; merlin }
  let is_useful_to_memoize = true

  let encode { src; dst; merlin } path target : Sexp.t =
    List [ path src; target dst; Atom (Bool.to_string merlin) ]
  ;;

  let action { src; dst; merlin = _ } ~ectx:_ ~eenv:_ =
    Io.with_file_in_exn src ~f:(fun ic ->
      Io.with_file_out (Path.build dst) ~f:(fun oc ->
        output_string oc (line_directive src);
        Io.copy_channels ic oc));
    Fiber.return ()
  ;;
end

module A = Action_ext.Make (Spec)

module DB = struct
  module Persistent = Dune_util.Persistent.Make (struct
      type nonrec t = (Path.Build.t * Digest.t) Path.Build.Table.t

      let name = "COPY-LINE-DIRECTIVE-MAP"
      let sharing = true
      let version = 6

      let repr =
        Repr.abstract (Path.Build.Table.to_dyn (Dyn.pair Path.Build.to_dyn Digest.to_dyn))
      ;;
    end)

  let file = Path.relative Path.build_dir ".copy-db"

  let load () =
    try Persistent.load file with
    | (Sys_error _ | Unix.Unix_error _ | End_of_file) as exn ->
      Log.warn
        "Failed to read Merlin copy database"
        [ "error", Dyn.string (Printexc.to_string exn) ];
      None
  ;;

  let needs_dumping = ref false

  (* Only the build process keeps the table between rules. *)
  let t =
    lazy
      (match load () with
       | None -> Path.Build.Table.create 128
       | Some t -> t)
  ;;

  let dump () =
    if !needs_dumping && Path.build_dir_exists ()
    then (
      try
        Persistent.dump file (Lazy.force t);
        needs_dumping := false
      with
      | (Sys_error _ | Unix.Unix_error _) as exn ->
        Log.warn
          "Failed to write Merlin copy database"
          [ "error", Dyn.string (Printexc.to_string exn) ])
  ;;

  let load_destinations () =
    match load () with
    | None -> Path.Build.Map.empty
    | Some table ->
      Path.Build.Table.foldi table ~init:Path.Build.Map.empty ~f:(fun dst (src, _) acc ->
        Path.Build.Map.add_multi acc src dst)
      |> Path.Build.Map.map ~f:(List.sort ~compare:Path.Build.compare)
  ;;

  let producer = Dune_engine.Rule_cache.Workspace_local.producer

  let set ~digest ~src ~dst =
    let table = Lazy.force t in
    let entry = Option.map src ~f:(fun src -> src, digest) in
    let equal = Tuple.T2.equal Path.Build.equal Digest.equal in
    if not (Option.equal equal entry (Path.Build.Table.find table dst))
    then (
      needs_dumping := true;
      match entry with
      | None -> Path.Build.Table.remove table dst
      | Some entry -> Path.Build.Table.set table dst entry)
  ;;

  (* Redirection opens the file lazily and can flush after the enclosed
     action. If a nested copy# writes the same target, the action alone
     cannot say whether the directive survived. *)
  let has_directive ~src ~dst =
    let expected = line_directive (Path.build src) in
    try
      Io.with_file_in_exn (Path.build dst) ~f:(fun ic ->
        String.equal expected (really_input_string ic (String.length expected)))
    with
    | End_of_file | Sys_error _ | Unix.Unix_error _ -> false
  ;;

  type write =
    { dst : Path.Build.t
    ; src : Path.Build.t option
    ; redirected : bool
    }

  (* Newest writes first. A non-copy# write breaks the chain of sources. *)
  let rec writes redirects acc (action : Action.t) =
    let overwrite dst acc = { dst; src = None; redirected = false } :: acc in
    match action with
    | Extension _ ->
      (match A.of_action action with
       | Some { src; dst; merlin = true } ->
         let redirected = List.mem redirects dst ~equal:Path.Build.equal in
         { src = Path.as_in_build_dir src; dst; redirected } :: acc
       | Some { merlin = false; _ } | None -> acc)
    | Copy (_, dst)
    | Symlink (_, dst)
    | Hardlink (_, dst)
    | Write_file (dst, _, _)
    | Rename (_, dst) -> overwrite dst acc
    | Redirect_out (_, dst, _, action) ->
      writes (dst :: redirects) (overwrite dst acc) action
    | Redirect_out_atomic (dst, action) -> overwrite dst (writes redirects acc action)
    | Chdir (_, action)
    | Setenv (_, _, action)
    | Setenv_path (_, _, action)
    | With_accepted_exit_codes (_, action)
    | Redirect_in (_, _, action)
    | Ignore (_, action) -> writes redirects acc action
    | Progn actions | Pipe (_, actions) | Concurrent actions ->
      List.fold_left actions ~init:acc ~f:(writes redirects)
    | Run _
    | Echo _
    | Cat _
    | System _
    | Bash _
    | Remove_tree _
    | Mkdir _
    | Diff _
    | If_file_exists _ -> acc
  ;;

  let replay ~targets ~digest writes =
    (* Only the last write to a produced file is visible outside the rule. *)
    let _, ordered =
      List.fold_left
        writes
        ~init:(Path.Build.Set.empty, [])
        ~f:(fun (seen, acc) { src; dst; redirected } ->
          let keep =
            (not (Path.Build.Set.mem seen dst)) && Targets.Produced.mem targets dst
          in
          let src =
            match src with
            | Some src when keep && redirected && not (has_directive ~src ~dst) -> None
            | _ -> src
          in
          Path.Build.Set.add seen dst, (src, dst, keep) :: acc)
    in
    (* Resolve references to temporaries and overwritten files at the time
       of the read. Keep links to declared targets for Merlin to follow. *)
    let rec loop temps = function
      | [] -> ()
      | (src, dst, keep) :: rest ->
        let src =
          Option.bind src ~f:(fun path ->
            Option.value (Path.Build.Map.find temps path) ~default:src)
        in
        let temps =
          if keep
          then (
            set ~digest ~src ~dst;
            Path.Build.Map.remove temps dst)
          else Path.Build.Map.set temps dst src
        in
        loop temps rest
    in
    loop Path.Build.Map.empty ordered
  ;;

  (* Directory targets have no digest entry of their own. Look up an
     actual file and check that it belongs to this rule, not a temporary
     or another producer. *)
  let find_producer head writes =
    List.find_map writes ~f:(fun { dst; _ } ->
      match producer dst with
      | Some (_, targets) as entry
        when Path.Build.equal head (Targets.Produced.head targets) -> entry
      | _ -> None)
  ;;

  (* An unfinished action can still belong to another live goal. Retain its
     writes only until this watch iteration is replaced. *)
  let pending =
    let table = Path.Build.Table.create 16 in
    let run = ref Dune_engine.Run_id.Batch in
    fun () ->
      (match Process.Build.get () with
       | Some build ->
         let id = Process.Build.run_id build in
         if not (Dune_engine.Run_id.equal !run id)
         then (
           Path.Build.Table.clear table;
           run := id)
       | None -> ());
      table
  ;;

  let track (rule : Action.Full.t Action_builder.With_targets.t) =
    Action_builder.With_targets.map_build rule ~f:(fun build ->
      let open Action_builder.O in
      let* (action : Action.Full.t) = build in
      let writes = writes [] [] action.action in
      if List.exists writes ~f:(fun { src; _ } -> Option.is_some src)
      then
        let+ () =
          Action_builder.record_success
            (Memo.of_thunk (fun () ->
               Option.iter (Targets.head rule.targets) ~f:(fun head ->
                 let previous = Option.map (find_producer head writes) ~f:fst in
                 Path.Build.Table.set (pending ()) head (previous, writes));
               Memo.return ()))
        in
        action
      else Action_builder.return action)
  ;;

  let flush ~success =
    let table = Lazy.force t in
    Path.Build.Table.filteri_inplace table ~f:(fun ~key:dst ~data:(_, digest) ->
      match producer dst with
      | Some (current, _) when Digest.equal current digest -> true
      | _ ->
        needs_dumping := true;
        false);
    Path.Build.Table.filteri_inplace
      (pending ())
      ~f:(fun ~key:head ~data:(previous, writes) ->
        match find_producer head writes with
        | None -> true
        | Some (digest, targets) ->
          (* An error before cache lookup can leave the old rule in the cache.
             A changed producer is conclusive even if another rule failed. *)
          if success || not (Option.equal Digest.equal previous (Some digest))
          then replay ~targets ~digest writes;
          false);
    dump ()
  ;;

  let () =
    At_exit.at_exit_ignore Dune_trace.at_exit (fun () ->
      match !Build_system.state with
      | Initializing -> ()
      | Build_succeeded__now_waiting_for_changes -> flush ~success:true
      | Build_failed__now_waiting_for_changes | Building _ | Restarting_current_build ->
        flush ~success:false)
  ;;
end

let action (context : Context.t) ~src ~dst =
  A.action { src; dst; merlin = Context.merlin context } |> Action.Full.make
;;

let builder context ~src ~dst =
  let open Action_builder.O in
  Action_builder.with_file_targets
    ~file_targets:[ dst ]
    (Action_builder.path src >>> Action_builder.return (action context ~src ~dst))
  |> DB.track
;;
