open Import

(* A Rocq object file ([lib/objFile.ml] in Rocq) starts with a 4-byte magic
   number, a 4-byte format version and the 8-byte position of its table of
   segments, all big-endian. The table is a 4-byte count followed, for each
   segment, by its name (4-byte length, then the bytes), its 8-byte position,
   its 8-byte length and the 16-byte MD5 of its contents.

   The segment [opaques] holds the bodies of opaque constants (proofs ended
   with [Qed]). Rocq reads it only when a command forces such a body, such as
   [Print Assumptions]. A compile that loads the file and forces no opaque body
   reads only the other segments, so the interface of the file is the list of
   the other segments with their digests. *)

let opaque_segment = "opaques"

type segment =
  { name : string
  ; digest : string
  }

exception Unknown_layout

let read_string ic len =
  let b = Bytes.create len in
  really_input ic b 0 len;
  Bytes.unsafe_to_string b
;;

let read_int32 ic =
  Int32.to_int (Bytes.get_int32_be (Bytes.of_string (read_string ic 4)) 0)
;;

let read_int64 ic = Bytes.get_int64_be (Bytes.of_string (read_string ic 8)) 0

let read_segments ic =
  let check b = if not b then raise_notrace Unknown_layout in
  let file_length = Int64.of_int (in_channel_length ic) in
  let in_file pos = Int64.compare pos 0L >= 0 && Int64.compare pos file_length <= 0 in
  check (String.equal (read_string ic 4) "Coq!");
  let version = read_int32 ic in
  let table = read_int64 ic in
  check (in_file table);
  seek_in ic (Int64.to_int table);
  let count = read_int32 ic in
  check (count >= 0 && count <= 1024);
  let read_segment () =
    let name_length = read_int32 ic in
    check (name_length >= 0 && name_length <= 1024);
    let name = read_string ic name_length in
    let pos = read_int64 ic in
    let length = read_int64 ic in
    check (in_file pos && in_file (Int64.add pos length));
    let digest = read_string ic 16 in
    { name; digest }
  in
  let rec loop n acc =
    if n = 0 then List.rev acc else loop (n - 1) (read_segment () :: acc)
  in
  version, loop count []
;;

let interface vo =
  let whole_file () =
    (* Unknown layout: the interface is the whole file *)
    sprintf "file %s\n" (Digest.to_string (Digest.file vo))
  in
  match Io.with_file_in vo ~f:read_segments with
  | exception (End_of_file | Unknown_layout) -> whole_file ()
  | version, segments ->
    if not (List.exists segments ~f:(fun s -> String.equal s.name opaque_segment))
    then whole_file ()
    else
      List.filter_map segments ~f:(fun { name; digest } ->
        if String.equal name opaque_segment
        then None
        else Some (sprintf "%s %s\n" name (Stdlib.Digest.to_hex digest)))
      |> List.cons (sprintf "version %d\n" version)
      |> String.concat ~sep:""
;;

module Spec = struct
  type ('path, 'target) t = 'path * 'target

  let name = "rocq-vo-interface"
  let version = 1
  let runs_process = false
  let can_run_in_action_runner = false
  let bimap (src, dst) f g = f src, g dst
  let is_useful_to_memoize = true
  let encode (src, dst) path target : Sexp.t = List [ path src; target dst ]

  let action (src, dst) ~ectx:_ ~eenv:_ =
    Io.write_file_exn (Path.build dst) (interface src);
    Fiber.return ()
  ;;
end

module A = Action_ext.Make (Spec)

let file vo = Path.Build.extend_basename vo ~suffix:(Filename.of_string_exn ".iface")

let rule ~vo =
  let iface = file vo in
  let open Action_builder.O in
  Action_builder.with_file_targets
    ~file_targets:[ iface ]
    (Action_builder.path (Path.build vo)
     >>> Action_builder.return (Action.Full.make (A.action (Path.build vo, iface))))
;;
