module M = Metrics
open Stdune
module Metrics = M
open Fiber.O

(* Dependencies form a series-parallel graph. We alternate between sequential sections
   ([Seq], whose children are checked in order) and parallel sections ([Par], whose
   children are checked concurrently). [Seq]/[Par] arrays always have at least two
   elements; single elements are represented as [Singleton], and empty sections as
   [Empty]. *)
module Static = struct
  type ('node, 'frame) t =
    | Empty
    | Singleton of 'node
    | Frame of 'frame * ('node, 'frame) t
    | Seq of ('node, 'frame) t Array.Immutable.t
    | Par of ('node, 'frame) t Array.Immutable.t

  let seq_section_length = function
    | Empty -> 0
    | Seq arr -> Array.Immutable.length arr
    | Singleton _ | Frame _ | Par _ -> 1
  ;;

  let rec first_seq_element = function
    | [] -> Code_error.raise "Deps.Static.flatten_seqs: nonempty section expected" []
    | Empty :: sections -> first_seq_element sections
    | Seq arr :: _ -> Array.Immutable.get arr 0
    | ((Singleton _ | Frame _ | Par _) as section) :: _ -> section
  ;;

  let copy_seq_section section ~dst ~pos =
    match section with
    | Empty -> ()
    | Seq arr ->
      Stdlib.Array.blit
        (Array.Immutable.to_array_unsafe arr)
        0
        dst
        pos
        (Array.Immutable.length arr)
    | (Singleton _ | Frame _ | Par _) as section -> dst.(pos) <- section
  ;;

  (* Dynamic sections are most-recent-first, so flatten them directly into their final array
     by filling it from the end. *)
  let flatten_seqs_rev (sections : ('node, 'frame) t list) : ('node, 'frame) t =
    let length =
      List.fold_left sections ~init:0 ~f:(fun length section ->
        length + seq_section_length section)
    in
    match length with
    | 0 -> Empty
    | 1 -> first_seq_element sections
    | length ->
      let flat = Array.make length (first_seq_element sections) in
      let pos = ref length in
      List.iter sections ~f:(fun section ->
        pos := !pos - seq_section_length section;
        copy_seq_section section ~dst:flat ~pos:!pos);
      Seq (Array.Immutable.of_array_unsafe flat)
  ;;

  let par_section_length = function
    | Empty -> 0
    | Par arr -> Array.Immutable.length arr
    | Singleton _ | Frame _ | Seq _ -> 1
  ;;

  let first_par_element sections =
    let rec loop i =
      if i = Array.length sections
      then Code_error.raise "Deps.Static.flatten_pars_init: nonempty section expected" []
      else (
        match sections.(i) with
        | Empty -> loop (i + 1)
        | Par arr -> Array.Immutable.get arr 0
        | (Singleton _ | Frame _ | Seq _) as section -> section)
    in
    loop 0
  ;;

  let copy_par_section section ~dst ~pos =
    match section with
    | Empty -> ()
    | Par arr ->
      Stdlib.Array.blit
        (Array.Immutable.to_array_unsafe arr)
        0
        dst
        pos
        (Array.Immutable.length arr)
    | (Singleton _ | Frame _ | Seq _) as section -> dst.(pos) <- section
  ;;

  (* Flatten a parallel section of [num_threads] threads, where thread [i]'s section is
     [f i], flattening nested [Par]s: (x | (y | z)) = (x | y | z). *)
  let flatten_pars_init num_threads ~f =
    let sections = Array.init num_threads ~f in
    let length = ref 0 in
    let already_flat = ref true in
    Array.iter sections ~f:(fun section ->
      (match section with
       | Empty | Par _ -> already_flat := false
       | Singleton _ | Frame _ | Seq _ -> ());
      length := !length + par_section_length section);
    match !length with
    | 0 -> Empty
    | 1 -> first_par_element sections
    | length ->
      if !already_flat
      then Par (Array.Immutable.of_array_unsafe sections)
      else (
        let flat = Array.make length (first_par_element sections) in
        let pos = ref 0 in
        Array.iter sections ~f:(fun section ->
          copy_par_section section ~dst:flat ~pos:!pos;
          pos := !pos + par_section_length section);
        Par (Array.Immutable.of_array_unsafe flat))
  ;;
end

type ('node, 'frame) t = ('node, 'frame) Static.t

let empty = Static.Empty

let is_empty = function
  | Static.Empty -> true
  | Singleton _ | Frame _ | Seq _ | Par _ -> false
;;

module Dynamic = struct
  (* The most recently discovered section is at the head of the list. *)
  type ('node, 'frame) t = ('node, 'frame) Static.t list

  let empty = []

  let append_seq t ~node =
    Counter.incr Metrics.Compute.edges;
    Static.Singleton node :: t
  ;;

  let append_frame t ~frame inner =
    match inner with
    | Static.Empty -> t
    | _ -> Static.Frame (frame, inner) :: t
  ;;

  let append_par_init t ~num_threads ~f =
    match Static.flatten_pars_init num_threads ~f with
    | Static.Empty -> t
    | section -> section :: t
  ;;

  (* The list is most-recent-first, so flatten it into the array from the end. *)
  let to_static (t : ('node, 'frame) t) : ('node, 'frame) Static.t =
    Static.flatten_seqs_rev t
  ;;
end

(* Note that dependencies should be checked in the order in which they were depended on to
   avoid recomputations of dependencies that are no longer relevant, and to eliminate
   spurious dependency cycles. This is why [changed_or_not] checks sequential sections in
   order rather than in parallel. *)
let changed_or_not (t : ('node, 'frame) t) ~is_current ~with_frame ~f =
  let rec loop ~ok_to_recompute_eagerly (t : ('node, 'frame) Static.t) =
    match t with
    | Empty -> Fiber.return Changed_or_not.Unchanged
    | Singleton node ->
      Counter.add Metrics.Restore.edges 1;
      f ~ok_to_recompute_eagerly node
    | Frame (frame, inner) ->
      (match inner with
       | Singleton node when is_current node ->
         Counter.add Metrics.Restore.edges 1;
         f ~ok_to_recompute_eagerly node
       | _ -> with_frame frame (fun () -> loop ~ok_to_recompute_eagerly inner))
    | Seq arr -> seq arr 0
    | Par arr ->
      Fiber.map_reduce_array
        (Array.Immutable.to_array_unsafe arr)
        ~empty:Changed_or_not.Unchanged
        ~combine:Changed_or_not.combine
        ~f:(fun section ->
          match section with
          | Static.Singleton node ->
            Counter.add Metrics.Restore.edges 1;
            f ~ok_to_recompute_eagerly:true node
          | Static.Frame _ as frame -> loop ~ok_to_recompute_eagerly:true frame
          | other -> loop ~ok_to_recompute_eagerly:false other)
  and seq arr index =
    if index < Array.Immutable.length arr
    then
      loop ~ok_to_recompute_eagerly:false (Array.Immutable.get arr index)
      >>= function
      | Changed_or_not.Unchanged -> seq arr (index + 1)
      | (Changed | Cancelled _) as res -> Fiber.return res
    else Fiber.return Changed_or_not.Unchanged
  in
  loop ~ok_to_recompute_eagerly:false t
;;

module For_debugging = struct
  let to_list (t : ('node, _) t) =
    let rec loop acc = function
      | Static.Empty -> acc
      | Singleton node -> node :: acc
      | Frame (_, inner) -> loop acc inner
      | Seq arr | Par arr ->
        Array.Immutable.fold_right arr ~init:acc ~f:(fun t acc -> loop acc t)
    in
    loop [] t
  ;;

  let to_dyn node_to_dyn t =
    let rec loop (t : _ Static.t) =
      match t with
      | Empty -> Dyn.variant "Empty" []
      | Singleton node -> Dyn.variant "Singleton" [ node_to_dyn node ]
      | Frame (_, inner) -> loop inner
      | Seq arr -> Dyn.variant "Seq" [ Dyn.list loop (Array.Immutable.to_list arr) ]
      | Par arr -> Dyn.variant "Par" [ Dyn.list loop (Array.Immutable.to_list arr) ]
    in
    loop t
  ;;
end
