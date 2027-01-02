open Import

module Dir_contents = struct
  type t =
    { files : Filename.Array.Set.t
    ; dirs : Filename.Array.Set.t
    ; rest : File_kind.t Filename.Array.Map.t
    }

  let repr =
    let set = Repr.view (Repr.list Filename.repr) ~to_:Filename.Array.Set.to_list in
    let rest =
      Repr.view
        (Repr.list (Repr.pair Filename.repr File_kind.repr))
        ~to_:Filename.Array.Map.to_list
    in
    Repr.record
      "fs-memo-dir-contents"
      [ Repr.field "files" set ~get:(fun t -> t.files)
      ; Repr.field "dirs" set ~get:(fun t -> t.dirs)
      ; Repr.field "rest" rest ~get:(fun t -> t.rest)
      ]
  ;;
end

let digest_repr = Repr.view Repr.string ~to_:Digest.to_string

module Fs_memo = struct
  module Stats = struct
    type t = string

    let int64_size = 8
    let int16_size = 2
    let mtime_offset = 0
    let ctime_offset = mtime_offset + int64_size
    let size_offset = ctime_offset + int64_size
    let dev_offset = size_offset + int64_size
    let ino_offset = dev_offset + int64_size
    let perm_offset = ino_offset + int64_size
    let length = perm_offset + int16_size
    let get t offset = String.get_int64_ne t offset |> Int64.to_int
    let set t offset value = Bytes.set_int64_ne t offset (Int64.of_int value)

    let create ~mtime ~ctime ~size ~perm ~dev ~ino =
      let t = Bytes.create length in
      set t mtime_offset (Time.to_ns mtime);
      set t ctime_offset (Time.to_ns ctime);
      set t size_offset size;
      set t dev_offset dev;
      set t ino_offset ino;
      Bytes.set_int16_ne t perm_offset perm;
      Bytes.unsafe_to_string t
    ;;

    let mtime t = Time.of_ns (get t mtime_offset)
    let ctime t = Time.of_ns (get t ctime_offset)
    let size t = get t size_offset
    let perm t = String.get_uint16_ne t perm_offset
    let dev t = get t dev_offset
    let ino t = get t ino_offset

    let equal_fields t ~mtime ~ctime ~size ~perm ~dev ~ino =
      get t mtime_offset = Time.to_ns mtime
      && get t ctime_offset = Time.to_ns ctime
      && get t size_offset = size
      && String.get_uint16_ne t perm_offset = perm
      && get t dev_offset = dev
      && get t ino_offset = ino
    ;;

    let repr =
      Repr.record
        "fs-memo-cached-digest-reduced-stats"
        [ Repr.field "mtime" Time.repr ~get:mtime
        ; Repr.field "ctime" Time.repr ~get:ctime
        ; Repr.field "size" Repr.int ~get:size
        ; Repr.field "perm" Repr.int ~get:perm
        ; Repr.field "dev" Repr.int ~get:dev
        ; Repr.field "ino" Repr.int ~get:ino
        ]
    ;;

    let%expect_test "time accessors" =
      let t =
        create
          ~mtime:(Time.of_ns 123_456_789)
          ~ctime:(Time.of_ns 987_654_321)
          ~size:0
          ~perm:0
          ~dev:0
          ~ino:0
      in
      Printf.printf "mtime: %d\n" (mtime t |> Time.to_ns);
      Printf.printf "ctime: %d\n" (ctime t |> Time.to_ns);
      [%expect
        {|
        mtime: 123456789
        ctime: 987654321 |}]
    ;;

    let%expect_test "integer accessors" =
      let t =
        create
          ~mtime:(Time.of_ns 0)
          ~ctime:(Time.of_ns 0)
          ~size:42
          ~perm:0o755
          ~dev:17
          ~ino:29
      in
      Printf.printf "size: %d\n" (size t);
      Printf.printf "perm: %o\n" (perm t);
      Printf.printf "dev: %d\n" (dev t);
      Printf.printf "ino: %d\n" (ino t);
      [%expect
        {|
        size: 42
        perm: 755
        dev: 17
        ino: 29 |}]
    ;;
  end

  type 'a file =
    { mutable contents : 'a
    ; mutable stats : Stats.t
    ; mutable stats_checked : int
    }

  type t =
    { mutable checked_key : int
    ; mutable max_timestamp : Time.t
    ; table : Digest.t file Path.Table.t
    ; dir_contents : Dir_contents.t file Path.Table.t
    }

  let file_repr contents_repr =
    Repr.record
      "fs-memo-cached-digest-file"
      [ Repr.mutable_field "contents" contents_repr ~get:(fun t -> t.contents)
      ; Repr.mutable_field "stats" Stats.repr ~get:(fun t -> t.stats)
      ; Repr.mutable_field "stats_checked" Repr.int ~get:(fun t -> t.stats_checked)
      ]
  ;;

  let repr =
    let table contents_repr =
      Repr.abstract (Path.Table.to_dyn (Repr.to_dyn (file_repr contents_repr)))
    in
    Repr.record
      "fs-memo-cached-digest"
      [ Repr.mutable_field "checked_key" Repr.int ~get:(fun t -> t.checked_key)
      ; Repr.mutable_field "max_timestamp" Time.repr ~get:(fun t -> t.max_timestamp)
      ; Repr.field "table" (table digest_repr) ~get:(fun t -> t.table)
      ; Repr.field "dir_contents" (table Dir_contents.repr) ~get:(fun t -> t.dir_contents)
      ]
  ;;

  let create () =
    { checked_key = 0
    ; table = Path.Table.create ()
    ; max_timestamp = Time.of_ns 0
    ; dir_contents = Path.Table.create ()
    }
  ;;
end

module Source_file_copy = struct
  type t =
    { src : Path.Source.t
    ; mutable src_stats : Fs_memo.Stats.t option
    ; dst_stats : Fs_memo.Stats.t
    ; dst_digest : Digest.t
    ; generation : int
    }

  let repr =
    Repr.record
      "source-file-copy"
      [ Repr.field "src" Path.Source.repr ~get:(fun t -> t.src)
      ; Repr.mutable_field "src_stats" (Repr.option Fs_memo.Stats.repr) ~get:(fun t ->
          t.src_stats)
      ; Repr.field "dst_stats" Fs_memo.Stats.repr ~get:(fun t -> t.dst_stats)
      ; Repr.field "dst_digest" digest_repr ~get:(fun t -> t.dst_digest)
      ; Repr.field "generation" Repr.int ~get:(fun t -> t.generation)
      ]
  ;;
end

module Rule_cache = struct
  module Entry = struct
    type t =
      { rule_digest : Digest.t
      ; dynamic_deps_stages : (Dep.Set.t * Digest.t) list
      ; targets_digest : Digest.t
      ; produced_targets : Digest.t Targets.Produced.t
      ; generation : int
      }

    let repr =
      Repr.record
        "rule-cache-workspace-local-entry"
        [ Repr.field "rule_digest" digest_repr ~get:(fun t -> t.rule_digest)
        ; Repr.field
            "dynamic_deps_stages"
            (Repr.list (Repr.pair (Repr.abstract Dep.Set.to_dyn) digest_repr))
            ~get:(fun t -> t.dynamic_deps_stages)
        ; Repr.field "targets_digest" digest_repr ~get:(fun t -> t.targets_digest)
        ; Repr.field
            "produced_targets"
            (Repr.abstract Targets.Produced.to_dyn)
            ~get:(fun t -> t.produced_targets)
        ; Repr.field "generation" Repr.int ~get:(fun t -> t.generation)
        ]
    ;;
  end

  type t =
    { rules : Entry.t Path.Build.Table.t
    ; digests : Entry.t Path.Build.Table.t
    }

  let repr =
    Repr.record
      "rule-cache-workspace-local-database"
      [ Repr.field
          "rules"
          (Repr.abstract (Path.Build.Table.to_dyn (Repr.to_dyn Entry.repr)))
          ~get:(fun t -> t.rules)
      ; Repr.field
          "digests"
          (Repr.abstract (Path.Build.Table.to_dyn (Repr.to_dyn Entry.repr)))
          ~get:(fun t -> t.digests)
      ]
  ;;

  let create () =
    { rules = Path.Build.Table.create 128; digests = Path.Build.Table.create 128 }
  ;;
end

module Subtree_invalidation = struct
  type t =
    { invalidated_subtrees : int Path.Build.Table.t
    ; mutable generation : int
    }

  let repr =
    Repr.record
      "workspace-cache-subtree-invalidation"
      [ Repr.field
          "invalidated_subtrees"
          (Repr.abstract (Path.Build.Table.to_dyn Dyn.int))
          ~get:(fun t -> t.invalidated_subtrees)
      ; Repr.mutable_field "generation" Repr.int ~get:(fun t -> t.generation)
      ]
  ;;

  let create () = { invalidated_subtrees = Path.Build.Table.create 16; generation = 0 }
  let is_empty t = Path.Build.Table.length t.invalidated_subtrees = 0

  let invalidate t root =
    t.generation <- t.generation + 1;
    Path.Build.Table.set t.invalidated_subtrees root t.generation
  ;;

  (* Take the maximum invalidation generation along the path to the root. *)
  let invalidation_generation invalidated_subtrees path =
    let rec loop path acc =
      let acc =
        match Path.Build.Table.find invalidated_subtrees path with
        | None -> acc
        | Some generation -> Int.max acc generation
      in
      match Path.Build.parent path with
      | None -> acc
      | Some path -> loop path acc
    in
    loop path 0
  ;;

  let is_valid t path ~generation =
    generation >= t.generation
    || is_empty t
    || generation >= invalidation_generation t.invalidated_subtrees path
  ;;

  let%expect_test "subtree invalidation generations" =
    let p s = Path.Build.relative Path.Build.root s in
    let t = create () in
    let check label path generation =
      Printf.printf "%s: %b\n" label (is_valid t (p path) ~generation)
    in
    check "empty gen0" "default/a/b" 0;
    invalidate t (p "default/a");
    Printf.printf "gen after a: %d\n" t.generation;
    check "root gen0" "default/a" 0;
    check "root gen1" "default/a" 1;
    check "desc gen0" "default/a/b/c" 0;
    check "desc gen1" "default/a/b/c" 1;
    check "ancestor gen0" "default" 0;
    check "sibling gen0" "default/other" 0;
    check "prefix-sibling gen0" "default/a_2" 0;
    invalidate t (p "default/a/b");
    check "child-inv desc gen1" "default/a/b/c" 1;
    check "child-inv desc gen2" "default/a/b/c" 2;
    check "child-inv sibling gen1" "default/a/x" 1;
    invalidate t (p "default/a");
    check "parent-inv overrides child gen2" "default/a/b/c" 2;
    check "parent-inv overrides child gen3" "default/a/b/c" 3;
    Path.Build.Table.clear t.invalidated_subtrees;
    check "after clear gen0" "default/a/b/c" 0;
    invalidate t (p "default/other");
    Printf.printf "gen after clear+inv: %d\n" t.generation;
    [%expect
      {|
      empty gen0: true
      gen after a: 1
      root gen0: false
      root gen1: true
      desc gen0: false
      desc gen1: true
      ancestor gen0: true
      sibling gen0: true
      prefix-sibling gen0: true
      child-inv desc gen1: false
      child-inv desc gen2: true
      child-inv sibling gen1: true
      parent-inv overrides child gen2: false
      parent-inv overrides child gen3: true
      after clear gen0: true
      gen after clear+inv: 4 |}]
  ;;
end

type t =
  { fs_memo : Fs_memo.t
  ; rule_cache : Rule_cache.t
  ; source_file_copies : Source_file_copy.t Path.Build.Table.t
  ; subtree_invalidation : Subtree_invalidation.t
  }

let file = Path.relative Path.build_dir ".db"
let old_digest_file = Path.relative Path.build_dir ".digest-db"

let repr =
  Repr.record
    "workspace-cache"
    [ Repr.field "fs_memo" Fs_memo.repr ~get:(fun t -> t.fs_memo)
    ; Repr.field "rule_cache" Rule_cache.repr ~get:(fun t -> t.rule_cache)
    ; Repr.field
        "source_file_copies"
        (Repr.abstract (Path.Build.Table.to_dyn (Repr.to_dyn Source_file_copy.repr)))
        ~get:(fun t -> t.source_file_copies)
    ; Repr.field "subtree_invalidation" Subtree_invalidation.repr ~get:(fun t ->
        t.subtree_invalidation)
    ]
;;

module P = Persistent.Make (struct
    type nonrec t = t

    let name = "WORKSPACE-CACHE"
    let version = 11
    let sharing = true
    let repr = repr
  end)

let cache =
  lazy
    (match P.load file with
     | None ->
       ( { fs_memo = Fs_memo.create ()
         ; rule_cache = Rule_cache.create ()
         ; source_file_copies = Path.Build.Table.create 128
         ; subtree_invalidation = Subtree_invalidation.create ()
         }
       , false )
     | Some t -> t, true)
;;

let get () = fst (Lazy.force cache)
let fs_memo () = (get ()).fs_memo
let rule_cache () = (get ()).rule_cache
let source_file_copies () = (get ()).source_file_copies
let loaded_from_disk () = snd (Lazy.force cache)
let needs_dumping = ref false
let is_dirty () = !needs_dumping

let mark_dirty () =
  if not !needs_dumping
  then (
    needs_dumping := true;
    Fpath.unlink_exn (Path.to_string file))
;;

let subtree_generation () =
  let { subtree_invalidation = { generation; _ }; _ } = get () in
  generation
;;

let invalidate_subtree root =
  let { rule_cache; source_file_copies; subtree_invalidation; _ } = get () in
  if
    Path.Build.Table.length rule_cache.digests > 0
    || Path.Build.Table.length source_file_copies > 0
  then (
    mark_dirty ();
    Subtree_invalidation.invalidate subtree_invalidation root)
;;

let is_generation_valid path ~generation =
  let { subtree_invalidation; _ } = get () in
  Subtree_invalidation.is_valid subtree_invalidation path ~generation
;;

(* We intentionally do not prune [rule_cache.rules] here. Rebuilding an existing
   directory target overwrites its [rules] entry in place, and deleted file
   targets are removed via [Rule_cache.remove_target]. Only permanently deleted
   subtrees leave orphaned [Entry.t] records, and pruning them would require
   scanning [rule_cache.rules] on every compaction. *)
let compact { rule_cache; source_file_copies; subtree_invalidation; _ } =
  if not (Subtree_invalidation.is_empty subtree_invalidation)
  then (
    Path.Build.Table.filteri_inplace
      rule_cache.digests
      ~f:(fun ~key:path ~data:{ Rule_cache.Entry.produced_targets; generation; _ } ->
        Subtree_invalidation.is_valid subtree_invalidation path ~generation
        &&
        let head = Targets.Produced.head produced_targets in
        Path.Build.equal path head
        || Subtree_invalidation.is_valid subtree_invalidation head ~generation);
    Path.Build.Table.filteri_inplace
      source_file_copies
      ~f:(fun ~key:path ~data:{ Source_file_copy.generation; _ } ->
        Subtree_invalidation.is_valid subtree_invalidation path ~generation);
    Path.Build.Table.clear subtree_invalidation.invalidated_subtrees)
;;

let dump () =
  if !needs_dumping && Path.build_dir_exists ()
  then (
    needs_dumping := false;
    Console.Status_line.with_overlay
      (Live (fun () -> Pp.hbox (Pp.text "Saving workspace cache...")))
      ~f:(fun () ->
        let t = get () in
        compact t;
        P.dump file t;
        Fpath.unlink_no_err (Path.to_string old_digest_file)))
;;

let at_exit = At_exit.at_exit Dune_trace.at_exit dump
let load_fs_memo () = Option.map (P.load file) ~f:(fun t -> t.fs_memo)
