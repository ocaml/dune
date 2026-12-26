type what =
  | Dir
  | File

let prng_mutex = Mutex0.create ()
let prng = lazy (Random.State.make_self_init ())

let next_rand () =
  Mutex0.protect prng_mutex (fun () -> Random.State.bits (Lazy.force prng))
;;

let try_paths_gen n ~relative ~dir ~prefix ~suffix ~f =
  assert (n > 0);
  let prefix = if prefix = "" then "" else prefix ^ "_" in
  let suffix = if suffix = "" then "" else "_" ^ suffix in
  let rec loop n =
    let path =
      let rnd = next_rand () land 0xFFFFFF in
      relative dir (Printf.sprintf "%s%06x%s" prefix rnd suffix)
    in
    match f path with
    | Ok res -> res
    | Error `Retry ->
      if n = 1
      then Code_error.raise "[Temp.try_paths] failed to find a good candidate" []
      else loop (n - 1)
  in
  loop n
;;

let try_paths n ~dir ~prefix ~suffix ~f =
  try_paths_gen n ~relative:Path.relative ~dir ~prefix ~suffix ~f
;;

let tmp_files = ref Path.Set.empty
let tmp_dirs = ref Path.Set.empty

let open_temp_file_fd ~perm ~append path =
  let flags =
    let flags = [ Unix.O_WRONLY; O_CREAT; O_EXCL; O_CLOEXEC; O_SHARE_DELETE ] in
    if append then Unix.O_APPEND :: flags else flags
  in
  match Unix.openfile path flags (Permissions.Mode.to_int perm) with
  | fd -> Ok (Fd.unsafe_of_unix_file_descr fd)
  | exception Unix.Unix_error (EEXIST, _, _) -> Error `Retry
;;

let create_temp_file_fd ~perm path =
  open_temp_file_fd ~perm ~append:false (Path.to_string path)
;;

let create_temp_file ?(perms = Permissions.Mode.private_file) path =
  create_temp_file_fd ~perm:perms path |> Result.map ~f:Fd.close
;;

let destroy = function
  | Dir -> Path.rm_rf ~chmod:true ~allow_external:true
  | File -> fun p -> Fpath.unlink_no_err (Path.to_string p)
;;

let create_temp_dir ?perms path =
  let dir = Path.to_string path in
  match Fpath.mkdir ?perms dir with
  | `Created -> Ok ()
  | `Already_exists -> Error `Retry
  | `Missing_parent_directory ->
    Code_error.raise
      "[Temp.create_temp_dir] called in a nonexistent directory"
      [ "dir", Path.to_dyn path ]
;;

let set = function
  | Dir -> tmp_dirs
  | File -> tmp_files
;;

let create ?perms = function
  | Dir -> create_temp_dir ?perms
  | File -> create_temp_file ?perms
;;

let () =
  let iter_and_clear r ~f =
    let tmp = !r in
    r := Path.Set.empty;
    Path.Set.iter tmp ~f
  in
  at_exit (fun () ->
    List.iter [ Dir; File ] ~f:(fun what ->
      let set = set what in
      iter_and_clear set ~f:(destroy what)))
;;

let temp_in_dir ?perms what ~dir ~prefix ~suffix =
  let path =
    let create = create ?perms what in
    try_paths 1000 ~dir ~prefix ~suffix ~f:(fun path ->
      Result.map (create path) ~f:(fun () -> path))
  in
  let set = set what in
  set := Path.Set.add !set path;
  path
;;

let create ?perms what ~prefix ~suffix =
  let dir =
    (* CR-someday amokhov: There are two issues with this: (i) we run this code
       every time we create a temporary file, which seems unnecessary; (ii) the
       resulting [dir] may end up being on a different partition, which could be
       a problem if we are using temporary files for atomic file operations.
       Perhaps, we should use something like [_build/.temp] instead? *)
    Filename.get_temp_dir_name () |> Path.of_filename_relative_to_initial_cwd
  in
  if Fpath.contains_path_sep prefix
  then
    Code_error.raise
      "Temp.create: prefix must not contain path elements"
      [ "prefix", Dyn.string prefix ];
  if Fpath.contains_path_sep suffix
  then
    Code_error.raise
      "Temp.create: suffix must not contain path elements"
      [ "suffix", Dyn.string suffix ];
  temp_in_dir ?perms what ~dir ~prefix ~suffix
;;

let destroy what fn =
  destroy what fn;
  let set = set what in
  set := Path.Set.remove !set fn
;;

let clear_dir dir =
  (match Fpath.clear_dir (Path.to_string dir) with
   | Cleared -> ()
   | Directory_does_not_exist ->
     (* We can end up here if the temporary directory has already been cleared,
        e.g. manually by the caller of [create Dir]. *)
     ());
  let remove_from_set ~set =
    set
    := Path.Set.filter !set ~f:(fun f ->
         let removed = (not (Path.equal f dir)) && Path.is_descendant ~of_:dir f in
         not removed)
  in
  remove_from_set ~set:tmp_files;
  remove_from_set ~set:tmp_dirs
;;

let temp_file =
  try_paths 1000 ~f:(fun candidate ->
    Result.map (create_temp_file candidate) ~f:(fun () -> candidate))
;;

let temp_dir ~parent_dir =
  try_paths 1000 ~dir:parent_dir ~f:(fun candidate ->
    Result.map (create_temp_dir candidate) ~f:(fun () -> candidate))
;;

module Monad (M : sig
    type 'a t

    val protect : f:(unit -> 'a t) -> finally:(unit -> unit) -> 'a t
  end) =
struct
  let with_temp_file ~dir ~prefix ~suffix ~f =
    match temp_file ~dir ~prefix ~suffix with
    | exception e -> f (Error e)
    | temp_file ->
      M.protect
        ~f:(fun () -> f (Ok temp_file))
        ~finally:(fun () -> Fpath.unlink_no_err (Path.to_string temp_file))
  ;;

  let with_temp_dir ~parent_dir ~prefix ~suffix ~f =
    match temp_dir ~parent_dir ~prefix ~suffix with
    | exception e -> f (Error e)
    | temp_dir ->
      M.protect
        ~f:(fun () -> f (Ok temp_dir))
        ~finally:(fun () -> Path.rm_rf ~allow_external:true temp_dir)
  ;;
end

module Id = Monad (struct
    type 'a t = 'a

    let protect = Exn.protect
  end)

let with_temp_file = Id.with_temp_file
let with_temp_dir = Id.with_temp_dir

let with_temp_file_fd ?(perm = Permissions.Mode.private_file) ~dir ~prefix ~suffix ~f () =
  match
    try_paths 1000 ~dir ~prefix ~suffix ~f:(fun path ->
      create_temp_file_fd ~perm path |> Result.map ~f:(fun fd -> path, fd))
  with
  | exception e -> f (Error e)
  | (path, fd) as file ->
    Exn.protect
      ~f:(fun () -> f (Ok file))
      ~finally:(fun () ->
        Exn.protect
          ~f:(fun () -> Fd.close fd)
          ~finally:(fun () -> Fpath.unlink_no_err (Path.to_string path)))
;;

module String_path = struct
  let try_paths ~dir ~prefix ~suffix ~f =
    try_paths_gen 1000 ~relative:Filename.concat ~dir ~prefix ~suffix ~f
  ;;

  let temp_file_fd
        ?(perm = Permissions.Mode.private_file)
        ?(append = false)
        ~dir
        ~prefix
        ~suffix
        ()
    =
    try_paths ~dir ~prefix ~suffix ~f:(fun path ->
      open_temp_file_fd ~perm ~append path |> Result.map ~f:(fun fd -> path, fd))
  ;;
end
