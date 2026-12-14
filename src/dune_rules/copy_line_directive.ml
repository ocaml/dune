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

let line_directive ~filename:fn ~line_number =
  let directive = if Foreign_language.has_foreign_extension ~fn then "line" else "" in
  sprintf "#%s %d %S\n" directive line_number fn
;;

module Spec = struct
  type ('path, 'target) t = 'path * 'target

  let name = "copy-line-directive"
  let version = 4
  let runs_process = false
  let can_run_in_action_runner = false
  let bimap (src, dst) f g = f src, g dst
  let is_useful_to_memoize = true
  let encode (src, dst) path target : Sexp.t = List [ path src; target dst ]

  let action (src, dst) ~ectx:_ ~eenv:_ =
    Io.with_file_in_exn src ~f:(fun ic ->
      Path.build dst
      |> Io.with_file_out ~f:(fun oc ->
        let fn = Path.drop_optional_build_context_maybe_sandboxed src in
        output_string oc (line_directive ~filename:(Path.to_string fn) ~line_number:1);
        Io.copy_channels ic oc));
    Fiber.return ()
  ;;
end

module A = Action_ext.Make (Spec)

let action ~src ~dst = Action.Full.make (A.action (src, dst))

let builder ~src ~dst =
  let open Action_builder.O in
  Action_builder.with_file_targets
    ~file_targets:[ dst ]
    (Action_builder.path src >>> Action_builder.return (action ~src ~dst))
;;
