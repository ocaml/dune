open Import

type kind =
  | Copy
  | Fallback

type copy =
  { src : Path.t Action_builder.t
  ; dst : Path.Build.t Action_builder.t
  ; kind : kind
  ; known : bool
  }

type link = kind * Path.Build.t

type source =
  | Known of link option Memo.t
  | Dynamic of link option Action_builder.t

type sources = source Path.Build.Map.t

let remove_extension file =
  let dir = Path.Build.parent_exn file in
  let basename =
    let basename = Path.Build.basename file |> Filename.to_string in
    match String.lsplit2 basename ~on:'.' with
    | Some (basename, _ext) -> basename
    | None -> basename
  in
  Path.Build.relative dir basename
;;

let origins ~(targets : Targets.Validated.t) copies =
  (* The expander collects in reverse order. Only the last write to a
     declared target is visible to other rules. *)
  let _, writes =
    List.fold_left
      copies
      ~init:(Path.Build.Set.empty, [])
      ~f:(fun (seen, writes) (kind, src, dst) ->
        let output =
          match Path.Build.parent dst with
          | Some dir ->
            Path.Build.equal dir targets.root
            && Filename.Set.mem targets.files (Path.Build.basename dst)
            && not (Path.Build.Set.mem seen dst)
          | None -> false
        in
        Path.Build.Set.add seen dst, (kind, src, dst, output) :: writes)
  in
  let empty = Path.Build.Map.empty in
  let _, outputs =
    List.fold_left
      writes
      ~init:(empty, empty)
      ~f:(fun (temps, outputs) (kind, src, dst, output) ->
        let origin =
          match Path.as_in_build_dir src with
          | None -> None
          | Some path
            when kind = Fallback && not (Path.Build.equal path (remove_extension dst)) ->
            None
          | Some path ->
            Option.value (Path.Build.Map.find temps path) ~default:(Some (kind, path))
        in
        if output
        then Path.Build.Map.remove temps dst, Path.Build.Map.set outputs dst origin
        else Path.Build.Map.set temps dst origin, outputs)
  in
  outputs
;;

let sources ~targets = function
  | [] -> Path.Build.Map.empty
  | copies ->
    let by_target =
      let open Action_builder.O in
      let+ copies =
        Action_builder.List.map copies ~f:(fun { src; dst; kind; _ } ->
          let+ src
          and+ dst in
          kind, src, dst)
      in
      origins ~targets copies
    in
    let find dst origins = Option.join (Path.Build.Map.find origins dst) in
    let source =
      if List.for_all copies ~f:(fun copy -> copy.known)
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

module DB = struct
  (* Needed to tell resolve the configuration of sources merlin gives us.

     This is all ugly and doesn't work well for watch mode, but it's better
     than the old hack. It's temporary until we have something RPC based.
  *)
  module Persistent = Dune_util.Persistent.Make (struct
      type nonrec t = Path.Build.t Path.Build.Table.t

      let name = "COPY-LINE-DIRECTIVE-MAP"
      let sharing = true
      let version = 4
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
      needs_dumping := false;
      Persistent.dump file (Lazy.force t))
  ;;

  let () = At_exit.at_exit_ignore Dune_trace.at_exit dump

  let load_destinations () =
    match Persistent.load file with
    | None -> Path.Build.Map.empty
    | Some table ->
      Path.Build.Table.foldi table ~init:Path.Build.Map.empty ~f:(fun dst src acc ->
        Path.Build.Map.add_multi acc src dst)
      |> Path.Build.Map.map ~f:(List.sort ~compare:Path.Build.compare)
  ;;

  (* A copy can read a file that the same action overwrites later. Keep
     track of these readers so they keep the source they actually copied. *)
  let readers = Path.Build.Table.create 16

  let set ~src ~dst =
    let t = Lazy.force t in
    let _, src = Path.Build.split_sandbox_root src in
    let _, dst = Path.Build.split_sandbox_root dst in
    needs_dumping := true;
    let record src dst =
      Path.Build.Table.set t dst src;
      if Path.Build.Table.mem t src
      then (
        let paths =
          Path.Build.Table.find readers src |> Option.value ~default:Path.Build.Set.empty
        in
        Path.Build.Table.set readers src (Path.Build.Set.add paths dst))
    in
    (match Path.Build.Table.find readers dst with
     | None -> ()
     | Some paths ->
       Path.Build.Table.remove readers dst;
       let previous = Path.Build.Table.find_exn t dst in
       Path.Build.Set.iter paths ~f:(fun path ->
         if Path.Build.equal (Path.Build.Table.find_exn t path) dst
         then record previous path));
    record src dst
  ;;
end

let line_directive ~filename:fn ~line_number =
  let directive = if Foreign_language.has_foreign_extension ~fn then "line" else "" in
  sprintf "#%s %d %S\n" directive line_number fn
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
  let version = 3
  let runs_process = false
  let can_run_in_action_runner = false
  let bimap (src, dst, merlin) f g = f src, g dst, merlin
  let is_useful_to_memoize = true

  let encode (src, dst, merlin) path target : Sexp.t =
    List [ path src; target dst; Atom (Bool.to_string (bool_of_merlin merlin)) ]
  ;;

  let action (src, dst, merlin) ~ectx:_ ~eenv:_ =
    Io.with_file_in_exn src ~f:(fun ic ->
      Path.build dst
      |> Io.with_file_out ~f:(fun oc ->
        let fn = Path.drop_optional_build_context_maybe_sandboxed src in
        output_string oc (line_directive ~filename:(Path.to_string fn) ~line_number:1);
        Io.copy_channels ic oc));
    (match merlin with
     | No -> ()
     | Yes -> Path.as_in_build_dir src |> Option.iter ~f:(fun src -> DB.set ~src ~dst));
    Fiber.return ()
  ;;
end

module A = Action_ext.Make (Spec)

let action (context : Context.t) ~src ~dst =
  A.action (src, dst, if Context.merlin context then Spec.Yes else No) |> Action.Full.make
;;

let builder context ~src ~dst =
  let open Action_builder.O in
  Action_builder.with_file_targets
    ~file_targets:[ dst ]
    (Action_builder.path src >>> Action_builder.return (action context ~src ~dst))
;;
