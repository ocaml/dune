open Stdune

module T = struct
  type t = Blake3_mini.Digest.t

  let to_string = Blake3_mini.Digest.to_hex
  let to_dyn s = Dyn.variant "digest" [ String (to_string s) ]
  let compare x y = Ordering.of_int (Blake3_mini.Digest.compare x y)
end

include T
module C = Comparable.Make (T)
module Set = C.Set
module Map = C.Map

module Hasher = struct
  type t = Blake3_mini.t

  let singleton = lazy (Blake3_mini.create ())
  let singleton_in_use = ref false

  let with_singleton f x =
    if !singleton_in_use
    then
      Code_error.raise
        "[Hasher.with_singleton] called within argument function to \
         [Hasher.with_singleton], which is not allowed."
        []
    else (
      let hasher = Lazy.force singleton in
      singleton_in_use := true;
      match
        f hasher x;
        Blake3_mini.digest hasher
      with
      | digest ->
        Blake3_mini.reset hasher;
        singleton_in_use := false;
        digest
      | exception exn ->
        let exn = Exn_with_backtrace.capture exn in
        Blake3_mini.reset hasher;
        singleton_in_use := false;
        Exn_with_backtrace.reraise exn)
  ;;

  let pool = ref []
  let pool_mutex = Mutex.create ()

  let take_pooled () =
    Mutex.lock pool_mutex;
    let hasher =
      match !pool with
      | hasher :: rest ->
        pool := rest;
        hasher
      | [] -> Blake3_mini.create ()
    in
    Mutex.unlock pool_mutex;
    hasher
  ;;

  let release_pooled hasher =
    Mutex.lock pool_mutex;
    pool := hasher :: !pool;
    Mutex.unlock pool_mutex
  ;;

  let with_pooled f x =
    let hasher = take_pooled () in
    match
      f hasher x;
      Blake3_mini.digest hasher
    with
    | digest ->
      Blake3_mini.reset hasher;
      release_pooled hasher;
      digest
    | exception exn ->
      let exn = Exn_with_backtrace.capture exn in
      Blake3_mini.reset hasher;
      release_pooled hasher;
      Exn_with_backtrace.reraise exn
  ;;
end

let open_for_digest file =
  (* On Windows, if this function is invoked in a background thread,
     if can happen that the file is not properly closed.
     [O_SHARE_DELETE] ensures that the main thread can delete it even if it
     is still open. See #8243. *)
  Unix.openfile file [ Unix.O_RDONLY; O_SHARE_DELETE; O_CLOEXEC ] 0
  |> Fd.unsafe_of_unix_file_descr
;;

let digest_and_close_fd fd =
  let start = Counter.Timer.start () in
  let res =
    Exn.protectx
      fd
      ~f:(fun fd -> Blake3_mini.fd (Fd.unsafe_to_unix_file_descr fd))
      ~finally:Fd.close
  in
  Counter.Timer.stop Metrics.Digest.File.time start;
  res
;;

let file file =
  Counter.incr Metrics.Digest.File.count;
  let fd =
    match open_for_digest file with
    | fd -> fd
    | exception exn -> reraise exn
  in
  digest_and_close_fd fd
;;

let file_async =
  let digest_throttle = lazy (Fiber.Throttle.create 32) in
  fun file ->
    Fiber.Throttle.run (Lazy.force digest_throttle) ~size:1 ~f:(fun () ->
      let open Fiber.O in
      let start = Counter.Timer.start () in
      let+ digest, size =
        Dune_scheduler.Scheduler.async_exn (fun () -> Blake3_mini.file_with_size file)
      in
      Counter.incr Metrics.Digest.File.count;
      Counter.add Metrics.Digest.File.bytes size;
      Counter.Timer.stop Metrics.Digest.File.time start;
      digest)
;;

let equal = Blake3_mini.Digest.equal
let hash = Blake3_mini.Digest.hash
let file p = file (Path.to_string p)
let file_async p = file_async (Path.to_string p)
let from_hex s = Blake3_mini.Digest.of_hex s

let feed_string_raw hasher s =
  Counter.add Metrics.Digest.Value.bytes (String.length s);
  Blake3_mini.feed_string hasher s ~pos:0 ~len:(String.length s)
;;

let feed_bytes_raw hasher bytes ~len =
  Counter.add Metrics.Digest.Value.bytes len;
  Blake3_mini.feed_string hasher (Bytes.unsafe_to_string bytes) ~pos:0 ~len
;;

let feed_bool hasher scratch b =
  Bytes.set scratch 0 (if b then '\001' else '\000');
  feed_bytes_raw hasher scratch ~len:1
;;

let feed_int hasher scratch i =
  Stdlib.Bytes.set_int64_le scratch 0 (Int64.of_int i);
  feed_bytes_raw hasher scratch ~len:8
;;

let feed_string hasher scratch s =
  feed_int hasher scratch (String.length s);
  feed_string_raw hasher s
;;

let feed_int_and_int64 hasher scratch first second =
  Stdlib.Bytes.set_int64_le scratch 0 (Int64.of_int first);
  Stdlib.Bytes.set_int64_le scratch 8 second;
  feed_bytes_raw hasher scratch ~len:16
;;

let feed_int_and_int hasher scratch first second =
  feed_int_and_int64 hasher scratch first (Int64.of_int second)
;;

let feed_int_and_bool hasher scratch i b =
  Stdlib.Bytes.set_int64_le scratch 0 (Int64.of_int i);
  Bytes.set scratch 8 (if b then '\001' else '\000');
  feed_bytes_raw hasher scratch ~len:9
;;

let feed_string_raw_and_bool hasher scratch string bool =
  let length = String.length string in
  if length < Bytes.length scratch
  then (
    Bytes.unsafe_blit_string ~src:string ~src_pos:0 ~dst:scratch ~dst_pos:0 ~len:length;
    Bytes.set scratch length (if bool then '\001' else '\000');
    feed_bytes_raw hasher scratch ~len:(length + 1))
  else (
    feed_string_raw hasher string;
    feed_bool hasher scratch bool)
;;

let rec feed_repr : type a. Hasher.t -> Bytes.t -> a Repr.t -> a -> unit =
  fun hasher scratch repr value ->
  match repr with
  | Unit -> feed_int_and_bool hasher scratch 1 false
  | Bool -> feed_int_and_bool hasher scratch 2 value
  | Int -> feed_int_and_int hasher scratch 3 value
  | String ->
    feed_int_and_int hasher scratch 4 (String.length value);
    feed_string_raw hasher value
  | Int32 -> feed_int_and_int64 hasher scratch 12 (Int64.of_int32 value)
  | Int64 -> feed_int_and_int64 hasher scratch 13 value
  | Nativeint -> feed_int_and_int64 hasher scratch 14 (Int64.of_nativeint value)
  | Bytes ->
    feed_int_and_int hasher scratch 15 (Bytes.length value);
    feed_bytes_raw hasher value ~len:(Bytes.length value)
  | Char -> feed_int_and_int hasher scratch 16 (Char.code value)
  | Float -> feed_int_and_int64 hasher scratch 17 (Int64.bits_of_float value)
  | Option repr ->
    (match value with
     | None -> feed_int_and_bool hasher scratch 5 false
     | Some x ->
       feed_int_and_bool hasher scratch 5 true;
       feed_repr hasher scratch repr x)
  | List repr ->
    feed_int_and_int hasher scratch 6 (List.length value);
    List.iter value ~f:(feed_repr hasher scratch repr)
  | Array repr ->
    feed_int_and_int hasher scratch 7 (Array.length value);
    Array.iter value ~f:(feed_repr hasher scratch repr)
  | Pair (left, right) ->
    feed_int hasher scratch 8;
    let left_value, right_value = value in
    feed_repr hasher scratch left left_value;
    feed_repr hasher scratch right right_value
  | Triple (first, second, third) ->
    feed_int hasher scratch 9;
    let first_value, second_value, third_value = value in
    feed_repr hasher scratch first first_value;
    feed_repr hasher scratch second second_value;
    feed_repr hasher scratch third third_value
  | Quadruple (first, second, third, fourth) ->
    feed_int hasher scratch 18;
    let first_value, second_value, third_value, fourth_value = value in
    feed_repr hasher scratch first first_value;
    feed_repr hasher scratch second second_value;
    feed_repr hasher scratch third third_value;
    feed_repr hasher scratch fourth fourth_value
  | Fix repr -> feed_repr hasher scratch (Lazy.force repr) value
  | Record (_, fields) ->
    feed_int hasher scratch 10;
    feed_repr_fields hasher scratch fields value
  | Variant (_, cases) -> feed_repr_cases hasher scratch cases value
  | View { repr; to_ } -> feed_repr hasher scratch repr (to_ value)
  | Abstract _ ->
    Code_error.raise
      "Digest.repr does not support Repr.abstract"
      [ "repr", Dyn.string "<abstract>" ]

and feed_repr_fields : type a. Hasher.t -> Bytes.t -> a Repr.field list -> a -> unit =
  fun hasher scratch fields value ->
  feed_int hasher scratch (List.length fields);
  List.iter fields ~f:(fun (Repr.Field { name; repr; get }) ->
    feed_string hasher scratch name;
    feed_repr hasher scratch repr (get value))

and feed_repr_cases : type a. Hasher.t -> Bytes.t -> a Repr.case list -> a -> unit =
  fun hasher scratch cases value ->
  match cases with
  | [] ->
    feed_int hasher scratch 11;
    Code_error.raise
      "Repr.variant: value did not match any case"
      [ "value", Dyn.string "<opaque>" ]
  | Repr.Case0 { tag; test } :: rest ->
    if test value
    then (
      feed_int_and_int hasher scratch 11 (String.length tag);
      feed_string_raw_and_bool hasher scratch tag false)
    else feed_repr_cases hasher scratch rest value
  | Repr.Case1 { tag; repr; proj } :: rest ->
    (match proj value with
     | Some argument ->
       feed_int_and_int hasher scratch 11 (String.length tag);
       feed_string_raw_and_bool hasher scratch tag true;
       feed_repr hasher scratch repr argument
     | None -> feed_repr_cases hasher scratch rest value)
;;

module Feed = struct
  type hasher = Hasher.t
  type 'a t = hasher -> 'a -> unit

  let contramap a ~f hasher b = a hasher (f b)

  let string hasher s =
    Counter.add Metrics.Digest.Value.bytes (String.length s);
    Blake3_mini.feed_string hasher s ~pos:0 ~len:(String.length s)
  ;;

  let bool = contramap string ~f:Bool.to_string
  let int = contramap string ~f:Int.to_string
  let repr repr hasher value = feed_repr hasher (Bytes.create 16) repr value

  let list feed_x hasher xs =
    int hasher (List.length xs);
    List.iter xs ~f:(feed_x hasher)
  ;;

  let option feed_x hasher option_x = Option.iter option_x ~f:(feed_x hasher)

  let tuple2 feed_a feed_b hasher (a, b) =
    feed_a hasher a;
    feed_b hasher b
  ;;

  let tuple3 feed_a feed_b feed_c hasher (a, b, c) =
    feed_a hasher a;
    feed_b hasher b;
    feed_c hasher c
  ;;

  let digest hasher digest = contramap string ~f:to_string hasher digest
  let compute_digest t x = Hasher.with_singleton t x
  let compute_digest_pooled t x = Hasher.with_pooled t x
end

module Manual = struct
  type t =
    { hasher : Blake3_mini.t
    ; buffer : Bytes.t
    ; mutable pos : int
    }

  let buffer_length = 32768
  let released_pos = buffer_length + 1

  let make_state () =
    { hasher = Blake3_mini.create (); buffer = Bytes.create buffer_length; pos = 0 }
  ;;

  let primary = make_state ()
  let primary_in_use = ref false
  let pool = ref []

  let create () =
    if not !primary_in_use
    then (
      primary_in_use := true;
      primary.pos <- 0;
      primary)
    else (
      match !pool with
      | t :: rest ->
        pool := rest;
        t.pos <- 0;
        t
      | [] -> make_state ())
  ;;

  let release t =
    if t.pos <= buffer_length
    then (
      Blake3_mini.reset t.hasher;
      t.pos <- released_pos;
      if Stdlib.( == ) t primary then primary_in_use := false else pool := t :: !pool)
  ;;

  let flush t =
    if t.pos > buffer_length
    then Code_error.raise "Digest.Manual handle used after get or reset" [];
    if t.pos > 0
    then (
      Blake3_mini.feed_bytes ~pos:0 ~len:t.pos t.hasher t.buffer;
      t.pos <- 0)
  ;;

  let feed_string t value =
    let length = String.length value in
    if length > buffer_length
    then (
      flush t;
      Blake3_mini.feed_string ~pos:0 ~len:length t.hasher value)
    else (
      if t.pos + length > buffer_length then flush t;
      Bytes.unsafe_blit_string
        ~src:value
        ~src_pos:0
        ~dst:t.buffer
        ~dst_pos:t.pos
        ~len:length;
      t.pos <- t.pos + length)
  ;;

  let int t value =
    if t.pos + 8 > buffer_length then flush t;
    Stdlib.Bytes.set_int64_le t.buffer t.pos (Int64.of_int value);
    t.pos <- t.pos + 8
  ;;

  let bool t value =
    if t.pos >= buffer_length then flush t;
    Bytes.unsafe_set t.buffer t.pos (if value then '\001' else '\000');
    t.pos <- t.pos + 1
  ;;

  let string t value =
    let length = String.length value in
    if length <= buffer_length - t.pos - 8
    then (
      Stdlib.Bytes.set_int64_le t.buffer t.pos (Int64.of_int length);
      Bytes.unsafe_blit_string
        ~src:value
        ~src_pos:0
        ~dst:t.buffer
        ~dst_pos:(t.pos + 8)
        ~len:length;
      t.pos <- t.pos + 8 + length)
    else (
      int t length;
      feed_string t value)
  ;;

  let string_with_separator t left ~separator right =
    int t (String.length left + String.length separator + String.length right);
    feed_string t left;
    feed_string t separator;
    feed_string t right
  ;;

  let option t ~f = function
    | None -> bool t false
    | Some x ->
      bool t true;
      f t x
  ;;

  let list t ~f xs =
    int t (List.length xs);
    List.iter xs ~f:(f t)
  ;;

  let rec sexp t = function
    | Sexp.Atom value ->
      int t 11;
      string t "Atom";
      bool t true;
      int t 4;
      string t value
    | List values ->
      int t 11;
      string t "List";
      bool t true;
      int t 6;
      list t ~f:sexp values
  ;;

  let repr t repr value =
    flush t;
    feed_repr t.hasher t.buffer repr value
  ;;

  let digest t value = feed_string t (Blake3_mini.Digest.to_binary value)

  let get t =
    match
      flush t;
      Blake3_mini.digest t.hasher
    with
    | digest ->
      release t;
      digest
    | exception exn ->
      let exn = Exn_with_backtrace.capture exn in
      release t;
      Exn_with_backtrace.reraise exn
  ;;

  let reset = release
end

let string s = Feed.compute_digest Feed.string s
let string_pooled s = Feed.compute_digest_pooled Feed.string s
let to_string_raw s = Blake3_mini.Digest.to_binary s
let digest_repr = Repr.view Repr.string ~to_:to_string

let repr_with compute_digest repr a =
  let start = Counter.Timer.start () in
  Counter.incr Metrics.Digest.Value.count;
  let res = compute_digest (Feed.repr repr) a in
  Counter.Timer.stop Metrics.Digest.Value.time start;
  res
;;

let repr repr a = repr_with Feed.compute_digest repr a
let repr_pooled repr a = repr_with Feed.compute_digest_pooled repr a

let path_with_executable_bit_with string_digest =
  let string_and_bool ~digest_hex ~bool =
    let suffix = if bool then "\001" else "\000" in
    string_digest (Blake3_mini.Digest.to_hex digest_hex ^ suffix)
  in
  fun ~executable ~content_digest ->
    string_and_bool ~digest_hex:content_digest ~bool:executable
;;

let path_with_executable_bit = path_with_executable_bit_with string
let path_with_executable_bit_pooled = path_with_executable_bit_with string_pooled

let file_with_executable_bit_pooled ~executable path =
  let content_digest = file path in
  path_with_executable_bit_pooled ~content_digest ~executable
;;

module Stats_for_digest = struct
  type t =
    { st_kind : Unix.file_kind
    ; executable : bool
    }

  let of_kind_and_perm ~st_kind ~perm =
    (* Check if any of the +x bits are set, ignore read and write *)
    let executable = 0o111 land perm <> 0 in
    { st_kind; executable }
  ;;

  let of_unix_stats (stats : Unix.stats) =
    of_kind_and_perm ~st_kind:stats.st_kind ~perm:stats.st_perm
  ;;

  let of_time_stat (stats : Stat.t) =
    of_kind_and_perm ~st_kind:stats.kind ~perm:stats.perm
  ;;
end

module Path_digest_error = struct
  type nonrec t =
    | Unexpected_kind
    | Unix_error of Unix_error.Detailed.t
end

exception E of Path_digest_error.t

let directory_digest_with =
  let directory_digest_version = 4 in
  let directory_digest_repr =
    Repr.(triple int (list (pair Filename.repr digest_repr)) bool)
  in
  fun repr_digest ~contents ~executable ->
    repr_digest directory_digest_repr (directory_digest_version, contents, executable)
;;

let path_with_stats_internal
      ~allow_dirs
      ~string_digest
      ~directory_digest
      ~file_with_executable_bit
      path
      (stats : Stats_for_digest.t)
  =
  let rec loop path (stats : Stats_for_digest.t) =
    match stats.st_kind with
    | S_LNK ->
      Unix_error.Detailed.catch
        (fun path ->
           let contents = Path.to_string path |> Unix.readlink |> string_digest in
           path_with_executable_bit_pooled
             ~executable:stats.executable
             ~content_digest:contents)
        path
      |> Result.map_error ~f:(fun x -> Path_digest_error.Unix_error x)
    | S_REG ->
      Unix_error.Detailed.catch
        (file_with_executable_bit ~executable:stats.executable)
        path
      |> Result.map_error ~f:(fun x -> Path_digest_error.Unix_error x)
    | S_DIR when allow_dirs ->
      (* CR-someday amokhov: The current digesting scheme has collisions for files
         and directories. It's unclear if this is actually a problem. If it turns
         out to be a problem, we should include [st_kind] into both digests. *)
      (match Path.readdir_unsorted path with
       | Error e -> Error (Path_digest_error.Unix_error e)
       | Ok listing ->
         (match
            List.rev_map listing ~f:(fun name ->
              let path = Path.relative_fname path name in
              let stats =
                match Path.lstat path with
                | Error e -> raise_notrace (E (Unix_error e))
                | Ok stat -> Stats_for_digest.of_unix_stats stat
              in
              let digest =
                match loop path stats with
                | Ok s -> s
                | Error e -> raise_notrace (E e)
              in
              name, digest)
            |> List.sort ~compare:(fun (x, _) (y, _) -> Filename.compare x y)
          with
          | exception E e -> Error e
          | contents -> Ok (directory_digest ~contents ~executable:stats.executable)))
    | S_DIR | S_BLK | S_CHR | S_FIFO | S_SOCK -> Error Unexpected_kind
  in
  match stats.st_kind with
  | S_DIR when not allow_dirs -> Error Path_digest_error.Unexpected_kind
  | S_BLK | S_CHR | S_LNK | S_FIFO | S_SOCK -> Error Unexpected_kind
  | _ -> loop path stats
;;

let path_with_stats ~allow_dirs path stats =
  path_with_stats_internal
    ~allow_dirs
    ~string_digest:string_pooled
    ~directory_digest:(directory_digest_with repr_pooled)
    ~file_with_executable_bit:file_with_executable_bit_pooled
    path
    stats
;;

let path_with_stats_async ~allow_dirs path stats =
  let digest () = path_with_stats ~allow_dirs path stats in
  match Config.(get background_digests) with
  | `Disabled -> Fiber.return (digest ())
  | `Enabled -> Dune_scheduler.Scheduler.async_exn digest
;;

let file_with_executable_bit ~executable path =
  let open Fiber.O in
  let+ content_digest = file_async path in
  path_with_executable_bit ~content_digest ~executable
;;
