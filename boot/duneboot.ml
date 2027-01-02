(** {2 Command line} *)

let () = Printexc.record_backtrace true

let concurrency, verbose, debug, secondary, force_byte_compilation, static, build_dir =
  let build_dir = ref "_boot" in
  let anon s = raise (Arg.Bad (Printf.sprintf "don't know what to do with %s\n" s)) in
  let concurrency = ref None in
  let verbose = ref false in
  let prog = Filename.basename Sys.argv.(0) in
  let debug = ref false in
  let secondary = ref false in
  let force_byte_compilation = ref false in
  let static = ref false in
  Arg.parse
    [ "-j", Int (fun n -> concurrency := Some n), "JOBS Concurrency"
    ; "--verbose", Set verbose, " Set the display mode"
    ; "--keep-generated-files", Unit ignore, " Keep generated files"
    ; "--debug", Set debug, " Enable various debugging options"
    ; "--secondary", Set secondary, " Use the secondary compiler installation"
    ; ( "--force-byte-compilation"
      , Set force_byte_compilation
      , " Force bytecode compilation even if ocamlopt is available" )
    ; "--static", Set static, " Build a static binary"
    ; "--boot-dir", Set_string build_dir, " Set the boot directory"
    ]
    anon
    (Printf.sprintf "Usage: %s <options>\nOptions are:" prog);
  !concurrency, !verbose, !debug, !secondary, !force_byte_compilation, !static, !build_dir
;;

(** {2 General configuration} *)

open Types

(** {2 Utility functions} *)

open Stdlib
open StdLabels
open MoreLabels
open Printf

module Option = struct
  include Option

  let iter t ~f = Option.iter f t
  let map t ~f = Option.map f t
  let bind t ~f = Option.bind t f
end

module Map = struct
  module type S = sig
    include Map.S

    val is_singleton : 'a t -> bool
    val of_list : (key * 'a) list -> 'a t
    val of_list_reduce : (key * 'a) list -> f:('a -> 'a -> 'a) -> 'a t
    val to_list : 'a t -> (key * 'a) list
  end

  module Make (S : Map.OrderedType) : S with type key = S.t = struct
    include Map.Make (S)

    let is_singleton t =
      (* [for_all] visits the root first, so this examines at most two nodes. *)
      let seen = ref false in
      for_all t ~f:(fun _ _ ->
        match !seen with
        | true -> false
        | false ->
          seen := true;
          true)
      && !seen
    ;;

    let of_list_reduce xs ~f =
      List.fold_left xs ~init:empty ~f:(fun acc (key, v) ->
        update acc ~key ~f:(function
          | None -> Some v
          | Some v' -> Some (f v' v)))
    ;;

    let of_list xs =
      of_list_reduce xs ~f:(fun _ _ -> failwith "of_list: key already exists")
    ;;

    let to_list t = bindings t
  end
end

module List = struct
  let partition_map_skip t ~f =
    let rec loop l m r = function
      | [] -> l, m, r
      | x :: xs ->
        (match f x with
         | `Skip -> loop l m r xs
         | `Left x -> loop (x :: l) m r xs
         | `Middle x -> loop l (x :: m) r xs
         | `Right x -> loop l m (x :: r) xs)
    in
    let l, m, r = loop [] [] [] t in
    List.(rev l, rev m, rev r)
  ;;

  let cons_opt x t =
    match x with
    | None -> t
    | Some x -> x :: t
  ;;

  include List
end

module Trie = struct
  module type S = sig
    module Map : Map.S

    type 'a t = 'a node Map.t

    and 'a node =
      | Node of 'a
      | Tree of 'a t

    val empty : 'a t
    val is_empty : _ t -> bool
    val map : 'a t -> f:('a -> 'b) -> 'b t
    val fold : 'a t -> f:('a -> 'acc -> 'acc) -> init:'acc -> 'acc
    val to_list : 'a t -> 'a list
    val filter_map : 'a t -> f:('a -> 'b option) -> 'b t
    val add_exn : 'a t -> Map.key list -> 'a -> 'a t
  end

  module Make (Map : Map.S) : S with module Map = Map = struct
    module Map = Map

    type 'a t = 'a node Map.t

    and 'a node =
      | Node of 'a
      | Tree of 'a t

    let empty = Map.empty

    let rec map t ~f =
      Map.map t ~f:(function
        | Node a -> Node (f a)
        | Tree t -> Tree (map t ~f))
    ;;

    let is_empty t = Map.is_empty t

    let rec fold t ~f ~init =
      Map.fold t ~init ~f:(fun ~key:_ ~data acc ->
        match data with
        | Node n -> f n acc
        | Tree t -> fold t ~f ~init:acc)
    ;;

    let to_list t = fold t ~init:[] ~f:List.cons

    let rec filter_map t ~f =
      Map.filter_map t ~f:(fun _key v ->
        match v with
        | Node a -> Option.map (f a) ~f:(fun x -> Node x)
        | Tree a ->
          let m = filter_map ~f a in
          if Map.is_empty m then None else Some (Tree m))
    ;;

    let add_exn : 'a t -> Map.key list -> 'a -> 'a t =
      fun t key v ->
      let rec loop t = function
        | [] -> t
        | [ key ] ->
          Map.update t ~key ~f:(function
            | None -> Some (Node v)
            | Some _ -> failwith "already set: overriding a final node")
        | key :: xs ->
          Map.update t ~key ~f:(function
            | Some (Node _) -> failwith "already set: overriding intermediate"
            | None -> Some (Tree (loop Map.empty xs))
            | Some (Tree t) -> Some (Tree (loop t xs)))
      in
      loop t key
    ;;
  end

  module Conv (From : S) (To : S) = struct
    let rec conv (t : _ From.t) ~node ~(key : From.Map.key -> To.Map.key) : _ To.t =
      From.Map.to_list t
      |> List.filter_map ~f:(fun ((k : From.Map.key), (v : _ From.node)) ->
        match v with
        | Node a -> Option.map (node a) ~f:(fun x -> key k, To.Node x)
        | Tree a ->
          let a = conv a ~node ~key in
          if To.is_empty a then None else Some (key k, To.Tree a))
      |> To.Map.of_list_reduce ~f:(fun _ a -> a)
    ;;
  end
end

module String = struct
  include String
  module Set = Set.Make (String)

  module Map = struct
    include Map.Make (String)

    let find x map =
      match find_opt x map with
      | None -> failwith (sprintf "failed to find %S" x)
      | Some s -> s
    ;;
  end

  module Trie = Trie.Make (Map)

  let lsplit2 s ~on =
    match index_opt s on with
    | None -> None
    | Some i -> Some (sub s ~pos:0 ~len:i, sub s ~pos:(i + 1) ~len:(length s - i - 1))
  ;;

  let split_lines s =
    let rec loop ~last_is_cr ~acc i j =
      if j = String.length s
      then (
        let acc =
          if j = i || (j = i + 1 && last_is_cr)
          then acc
          else String.sub s ~pos:i ~len:(j - i) :: acc
        in
        List.rev acc)
      else (
        match s.[j] with
        | '\r' -> loop ~last_is_cr:true ~acc i (j + 1)
        | '\n' ->
          let line =
            let len = if last_is_cr then j - i - 1 else j - i in
            String.sub s ~pos:i ~len
          in
          loop ~acc:(line :: acc) (j + 1) (j + 1) ~last_is_cr:false
        | _ -> loop ~acc i (j + 1) ~last_is_cr:false)
    in
    loop ~acc:[] 0 0 ~last_is_cr:false
  ;;
end

module Ml_kind = struct
  type t =
    [ `Mli
    | `Ml
    | `Mll
    ]

  let all = [ `Mli, ".mli"; `Ml, ".ml"; `Mll, ".mll" ]
  let ext t = List.assoc t all

  let of_ext ext =
    let all = List.map all ~f:(fun (x, y) -> y, x) in
    List.assoc_opt ext all
  ;;
end

module Ccomp = struct
  type t =
    [ `Msvc
    | `Other
    ]

  let of_string : string -> t = function
    | "msvc" -> `Msvc
    | _ -> `Other
  ;;
end

module Word_size = struct
  type t =
    [ `Thirty_two
    | `Sixty_four
    ]

  let of_string : string -> t = function
    | "32" -> `Thirty_two
    | "64" -> `Sixty_four
    | _ -> failwith "invalid word size"
  ;;
end

module Os_type = struct
  type t =
    [ `Unix
    | `Win32
    | `Cygwin
    ]

  let of_string : string -> t = function
    | "Unix" -> `Unix
    | "Win32" -> `Win32
    | "Cygwin" -> `Cygwin
    | _ -> failwith "invalid os_type"
  ;;
end

module Arch = struct
  type t =
    [ `arm64
    | `amd64
    | `other
    ]

  let of_string : string -> t = function
    | "arm64" -> `arm64
    | "amd64" | "x86_64" -> `amd64
    | _ -> `other
  ;;
end

module Module : sig
  module Name : sig
    type t

    val of_fname : string -> t
    val to_fname : t -> kind:Ml_kind.t -> string
    val of_string : string -> t
    val to_string : t -> string

    module Set : Set.S with type elt = t
    module Map : Map.S with type key = t
    module Trie : Trie.S with module Map = Map
  end

  module Obj : sig
    type t

    module Map : Map.S with type key = t

    val to_fname : t -> kind:Ml_kind.t -> string
    val to_name : t -> Name.t
    val of_name : Name.t -> t
  end

  module Path : sig
    type t

    val is_prefix : t -> prefix:t -> bool
    val is_intf_module : t -> Name.t -> bool
    val alias_suffix : t -> t
    val to_obj : t -> Obj.t
    val parent : t -> t
    val of_list : Name.t list -> t
    val to_list : t -> Name.t list
    val of_name : Name.t -> t
    val namespace : t -> prefix:Name.t -> t

    module Map : Map.S with type key = t
  end
end = struct
  module Name = struct
    include String

    let of_name x = x
    let double_underscore = "__"
    let to_string s = s

    let of_string s =
      assert (s <> "");
      (match s.[0] with
       | 'A' .. 'Z' -> ()
       | _ -> failwith ("invalid module " ^ s));
      for i = 1 to String.length s - 1 do
        match s.[i] with
        | 'A' .. 'Z' | 'a' .. 'z' | '_' | '0' .. '9' -> ()
        | _ -> failwith ("invalid module " ^ s)
      done;
      s
    ;;

    let to_fname t ~kind = String.uncapitalize_ascii t ^ Ml_kind.ext kind
    let to_name x = x

    let of_fname x =
      (match String.index_opt x '.' with
       | None -> x
       | Some len -> String.sub x ~pos:0 ~len)
      |> String.capitalize_ascii
      |> of_string
    ;;
  end

  module Obj = Name

  module Path = struct
    module T = struct
      type t = Name.t list

      let compare = List.compare ~cmp:Name.compare
    end

    include T

    module Map = struct
      include Map.Make (T)

      let find x map =
        match find_opt x map with
        | None -> failwith (sprintf "failed to find [%s]" (String.concat ~sep:";" x))
        | Some s -> s
      ;;
    end

    let alias_suffix = function
      | [] -> failwith "alias_suffix: invalid module path"
      | x :: xs -> (x ^ Name.double_underscore) :: xs
    ;;

    let is_prefix =
      let rec loop t prefix =
        match t, prefix with
        | _, [] -> true
        | [], _ :: _ -> false
        | x :: t, p :: prefix -> if x = p then loop t prefix else false
      in
      fun t ~prefix -> loop (List.rev t) (List.rev prefix)
    ;;

    let to_obj t =
      match t with
      | [] -> assert false
      | [ x ] -> x
      | x :: y :: xs ->
        (if x = y then y :: xs else t)
        |> List.rev
        |> String.concat ~sep:Name.double_underscore
    ;;

    let of_name t = [ t ]
    let of_list x = x
    let to_list x = x

    let parent = function
      | [] -> assert false
      | _ :: x -> x
    ;;

    let namespace t ~prefix = t @ [ prefix ]

    let is_intf_module t name =
      match t with
      | [] -> true
      | x :: _ -> Name.equal name x
    ;;
  end
end

let initial_cwd = Sys.getcwd ()
let ( ^/ ) = Filename.concat

let cc_path ~ccomp_type ~os_type path =
  match ccomp_type, os_type with
  | `Other, `Win32 ->
    String.map path ~f:(function
      | '\\' -> '/'
      | c -> c)
  | _, _ -> path
;;

let fatal fmt =
  ksprintf
    (fun s ->
       prerr_endline s;
       exit 2)
    fmt
;;

module Status_line = struct
  let num_jobs = ref 0
  let num_jobs_finished = ref 0
  let displayed = ref ""

  let display_status_line =
    Unix.(isatty stdout)
    ||
    match Sys.getenv_opt "INSIDE_EMACS" with
    | Some (_ : string) -> true
    | None -> false
  ;;

  let update jobs =
    if display_status_line && !num_jobs > 0
    then (
      let new_displayed =
        sprintf "Done: %d/%d (jobs: %d)" !num_jobs_finished !num_jobs jobs
      in
      Printf.printf "\r%*s\r%s%!" (String.length !displayed) "" new_displayed;
      displayed := new_displayed)
  ;;

  let clear () =
    if display_status_line then Printf.printf "\r%*s\r%!" (String.length !displayed) ""
  ;;

  let () = at_exit clear
end

module Io = struct
  (* Return a sorted list of entries in [path] as [path/entry] *)
  let readdir path = Sys.readdir path |> Array.to_list |> List.sort ~cmp:String.compare

  let open_out ?(must_overwrite = false) file =
    let flags =
      (if must_overwrite then Open_trunc else Open_excl)
      :: [ Open_wronly; Open_creat; Open_binary ]
    in
    open_out_gen flags 0o666 file
  ;;

  let input_lines ic =
    let rec loop ic acc =
      match input_line ic with
      | line -> loop ic (line :: acc)
      | exception End_of_file -> List.rev acc
    in
    loop ic []
  ;;

  let read_lines fn =
    let ic = open_in fn in
    let lines = input_lines ic in
    close_in ic;
    lines
  ;;

  let read_file fn =
    let ic = open_in_bin fn in
    let s = really_input_string ic (in_channel_length ic) in
    close_in ic;
    s
  ;;

  let with_file_out ?must_overwrite file ~f =
    let oc = open_out ?must_overwrite file in
    let res =
      try Ok (f oc) with
      | exn -> Error exn
    in
    close_out oc;
    match res with
    | Error e -> raise e
    | Ok s -> s
  ;;

  let do_then_copy ~f ~pp a b =
    let s = read_file a in
    with_file_out b ~f:(fun oc ->
      f oc;
      output_string oc (if pp then Pps.pp s else s))
  ;;

  (* copy a file - fails if the file exists *)
  let copy a b = do_then_copy ~pp:false ~f:(fun _ -> ()) a b

  (* copy a file and insert a header - fails if the file exists *)
  let copy_with_header ~pp ~header a b =
    do_then_copy ~pp ~f:(fun oc -> output_string oc header) a b
  ;;

  (* copy a file and insert a directive - fails if the file exists *)
  let copy_with_directive ~directive a b =
    do_then_copy ~pp:false ~f:(fun oc -> fprintf oc "#%s 1 %S\n" directive a) a b
  ;;

  let rec rm_rf fn =
    match Unix.lstat fn with
    | { st_kind = S_DIR; _ } ->
      clear fn;
      Unix.rmdir fn
    | _ -> Unix.unlink fn
    | exception Unix.Unix_error (ENOENT, _, _) -> ()

  and clear dir =
    List.iter (readdir dir) ~f:(fun fn ->
      let path = Filename.concat dir fn in
      rm_rf path)
  ;;
end

module Bin = struct
  let path =
    match Sys.getenv_opt "PATH" with
    | None -> []
    | Some s -> String.split_on_char s ~sep:(if Sys.win32 then ';' else ':')
  ;;

  let find_prog ~f =
    List.find_map path ~f:(fun dir -> Option.map (f dir) ~f:(fun fn -> dir, fn))
  ;;

  let exe = if Sys.win32 then ".exe" else ""

  let or_exe file =
    let files =
      let base = [ file ] in
      let with_exe = file ^ exe in
      if with_exe = file then base else with_exe :: base
    in
    List.find_opt files ~f:(fun s ->
      match Unix.stat s with
      | exception Unix.Unix_error (_, _, _) -> false
      | s -> s.st_kind = S_REG)
  ;;
end

(** {2 Concurrency level} *)

let concurrency =
  let try_run_and_capture_line (prog, args) =
    Bin.find_prog ~f:(fun dir ->
      if Sys.file_exists (dir ^/ prog) then Some prog else None)
    |> Option.bind ~f:(fun (dir, prog) ->
      let ic, oc, ec =
        let path = dir ^/ prog in
        let args = Array.of_list @@ (path :: args) in
        Unix.open_process_args_full path args (Unix.environment ())
      in
      let line =
        match input_line ic with
        | s -> Some s
        | exception End_of_file -> None
      in
      match Unix.close_process_full (ic, oc, ec), line with
      | WEXITED 0, Some s -> Some s
      | _ -> None)
  in
  match concurrency with
  | Some n -> n
  | None ->
    (* If no [-j] was given, try to autodetect the number of processors *)
    (if Sys.win32
     then Sys.getenv_opt "NUMBER_OF_PROCESSORS" |> Option.bind ~f:int_of_string_opt
     else
       [ "nproc", []
       ; "getconf", [ "_NPROCESSORS_ONLN" ]
       ; "getconf", [ "NPROCESSORS_ONLN" ]
       ]
       |> List.find_map ~f:(fun cmd ->
         try_run_and_capture_line cmd
         |> Option.bind ~f:(fun s -> int_of_string_opt (String.trim s))))
    |> Option.value ~default:1
;;

(** {2 Fibers} *)

module Fiber : sig
  (** Fibers *)

  (** This module is similar to the one in [../src/fiber] except that it is much
      less optimised and much easier to understand. You should look at the
      documentation of the other module to understand the API. *)

  type 'a t

  val return : 'a -> 'a t

  module O : sig
    val ( >>> ) : unit t -> 'a t -> 'a t
    val ( >>| ) : 'a t -> ('a -> 'b) -> 'b t
    val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
    val ( let* ) : 'a t -> ('a -> 'b t) -> 'b t
  end

  module Future : sig
      type 'a fiber
      type 'a t

      val wait : 'a t -> 'a fiber
    end
    with type 'a fiber := 'a t

  val fork : (unit -> 'a t) -> 'a Future.t t
  val fork_and_join : (unit -> 'a t) -> (unit -> 'b t) -> ('a * 'b) t
  val fork_and_join_unit : (unit -> unit t) -> (unit -> 'a t) -> 'a t
  val parallel_map : 'a list -> f:('a -> 'b t) -> 'b list t
  val parallel_iter : 'a list -> f:('a -> unit t) -> unit t

  module Process : sig
    val run : ?cwd:string -> string -> string list -> unit t
    val run_and_capture : ?cwd:string -> string -> string list -> string t
    val try_run_and_capture : ?cwd:string -> string -> string list -> string option t
  end

  val run : 'a t -> 'a
end = struct
  type 'a t = ('a -> unit) -> unit

  let return x k = k x

  module O = struct
    let ( >>> ) a b k = a (fun () -> b k)
    let ( >>= ) t f k = t (fun x -> f x k)
    let ( >>| ) t f k = t (fun x -> k (f x))
    let ( let+ ) = ( >>| )
    let ( let* ) = ( >>= )
  end

  open O

  let both a b = a >>= fun a -> b >>= fun b -> return (a, b)

  module Ivar = struct
    type 'a state =
      | Full of 'a
      | Empty of ('a -> unit) Queue.t

    type 'a t = { mutable state : 'a state }

    let create () = { state = Empty (Queue.create ()) }

    let fill t x =
      match t.state with
      | Full _ -> failwith "Fiber.Ivar.fill"
      | Empty q ->
        t.state <- Full x;
        Queue.iter (fun f -> f x) q
    ;;

    let read t k =
      match t.state with
      | Full x -> k x
      | Empty q -> Queue.push k q
    ;;
  end

  module Future = struct
    type 'a t = 'a Ivar.t

    let wait = Ivar.read
  end

  let fork f k =
    let ivar = Ivar.create () in
    f () (fun x -> Ivar.fill ivar x);
    k ivar
  ;;

  let fork_and_join f g =
    let* a = fork f in
    let* b = fork g in
    both (Future.wait a) (Future.wait b)
  ;;

  let fork_and_join_unit f g =
    let* a = fork f in
    let* b = fork g in
    Future.wait a >>> Future.wait b
  ;;

  let rec parallel_map l ~f =
    match l with
    | [] -> return []
    | x :: l ->
      let* future = fork (fun () -> f x) in
      let* l = parallel_map l ~f in
      let* x = Future.wait future in
      return (x :: l)
  ;;

  let rec parallel_iter l ~f =
    match l with
    | [] -> return ()
    | x :: l ->
      let* future = fork (fun () -> f x) in
      let* () = parallel_iter l ~f in
      Future.wait future
  ;;

  module Temp = struct
    module Files = Set.Make (String)

    let tmp_files = ref Files.empty

    let () =
      at_exit (fun () ->
        let fns = !tmp_files in
        tmp_files := Files.empty;
        Files.iter fns ~f:(fun fn ->
          try Sys.remove fn with
          | _ -> ()))
    ;;

    let file prefix suffix =
      let fn = Filename.temp_file prefix suffix in
      tmp_files := Files.add fn !tmp_files;
      fn
    ;;

    let destroy_file fn =
      (try Sys.remove fn with
       | _ -> ());
      tmp_files := Files.remove fn !tmp_files
    ;;
  end

  module Process = struct
    let running = Hashtbl.create concurrency

    exception Finished of int * Unix.process_status

    let rec wait_win32 () =
      match
        Hashtbl.iter running ~f:(fun ~key:pid ~data:_ ->
          let pid, status = Unix.waitpid [ WNOHANG ] pid in
          if pid <> 0 then raise_notrace (Finished (pid, status)))
      with
      | () ->
        ignore (Unix.select [] [] [] 0.001);
        wait_win32 ()
      | exception Finished (pid, status) -> pid, status
    ;;

    let wait = if Sys.win32 then wait_win32 else Unix.wait
    let waiting_for_slot = Queue.create ()

    let throttle () =
      if Hashtbl.length running >= concurrency
      then (
        let ivar = Ivar.create () in
        Queue.push ivar waiting_for_slot;
        Ivar.read ivar)
      else return ()
    ;;

    let restart_throttled () =
      while
        Hashtbl.length running < concurrency && not (Queue.is_empty waiting_for_slot)
      do
        Ivar.fill (Queue.pop waiting_for_slot) ()
      done
    ;;

    let open_temp_file () =
      let out = Temp.file "duneboot-" ".output" in
      let fd =
        Unix.openfile out [ O_WRONLY; O_CREAT; O_TRUNC; O_SHARE_DELETE; O_CLOEXEC ] 0o666
      in
      out, fd
    ;;

    let read_temp fn =
      let s = Io.read_file fn in
      Temp.destroy_file fn;
      s
    ;;

    let run_process ?cwd prog args ~split =
      let* () = throttle () in
      let stdout_fn, stdout_fd = open_temp_file () in
      let stderr_fn, stderr_fd =
        if split then open_temp_file () else stdout_fn, stdout_fd
      in
      let pid =
        let res =
          let max_retries = 5 in
          let initial_delay = 0.01 in
          let argv = Array.of_list (prog :: args) in
          let rec loop retries_left delay =
            Option.iter cwd ~f:Sys.chdir;
            let res =
              match Unix.create_process prog argv Unix.stdin stdout_fd stderr_fd with
              | pid -> Ok pid
              | exception exn -> Error exn
            in
            Option.iter cwd ~f:(fun (_ : string) -> Sys.chdir initial_cwd);
            match res with
            | Ok pid -> pid
            | Error (Unix.Unix_error (Unix.EAGAIN, _, _)) when retries_left > 0 ->
              Unix.sleepf delay;
              loop (retries_left - 1) (delay *. 2.0)
            | Error exn -> raise exn
          in
          try Ok (loop max_retries initial_delay) with
          | exn -> Error exn
        in
        Unix.close stdout_fd;
        if split then Unix.close stderr_fd;
        match res with
        | Ok pid -> pid
        | Error exn -> raise exn
      in
      let ivar = Ivar.create () in
      Hashtbl.add running ~key:pid ~data:ivar;
      let* (status : Unix.process_status) = Ivar.read ivar in
      let stdout_s = read_temp stdout_fn in
      let stderr_s = if split then read_temp stderr_fn else stdout_s in
      if stderr_s <> "" || status <> WEXITED 0 || verbose
      then (
        let cmdline = String.concat ~sep:" " (prog :: args) in
        let cmdline =
          match cwd with
          | Some x -> sprintf "cd %s && %s" x cmdline
          | None -> cmdline
        in
        Status_line.clear ();
        prerr_endline cmdline;
        prerr_string stderr_s;
        flush stderr);
      match status with
      | WEXITED 0 -> return (Ok stdout_s)
      | WEXITED n -> return (Error n)
      | WSIGNALED _ -> return (Error 255)
      | WSTOPPED _ -> assert false
    ;;

    let run ?cwd prog args =
      run_process ?cwd prog args ~split:false
      >>| function
      | Ok _ -> ()
      | Error n -> exit n
    ;;

    let run_and_capture ?cwd prog args =
      run_process ?cwd prog args ~split:true
      >>| function
      | Ok x -> x
      | Error n -> exit n
    ;;

    let try_run_and_capture ?cwd prog args =
      run_process ?cwd prog args ~split:true
      >>| function
      | Ok x -> Some x
      | Error _ -> None
    ;;
  end

  let run t =
    let result = ref None in
    t (fun x -> result := Some x);
    let rec loop () =
      if Hashtbl.length Process.running > 0
      then (
        Status_line.update (Hashtbl.length Process.running);
        let pid, status = Process.wait () in
        let ivar = Hashtbl.find Process.running pid in
        Hashtbl.remove Process.running pid;
        Ivar.fill ivar status;
        Process.restart_throttled ();
        loop ())
      else (
        match !result with
        | Some x -> x
        | None -> fatal "bootstrap got stuck!")
    in
    loop ()
  ;;
end

open Fiber.O
module Process = Fiber.Process

(** {2 OCaml tools} *)

module Libs = struct
  let ocaml_version = Scanf.sscanf Sys.ocaml_version "%d.%d" (fun a b -> a, b)

  let is_oxcaml =
    let check suffix = String.ends_with Sys.ocaml_version ~suffix in
    check "+ox" || check "+jst"
  ;;

  let external_libraries =
    let base = [ "unix"; "threads" ] in
    if ocaml_version >= (5, 0) && not is_oxcaml then base @ [ "runtime_events" ] else base
  ;;

  let make_lib lib =
    let root_module =
      Option.map lib.root_module ~f:(fun { name; entries } ->
        let name = Module.Name.of_string name in
        let entries = List.map ~f:Module.Name.of_string entries in
        { name; entries })
    in
    let main_module_name = Option.map ~f:Module.Name.of_string lib.main_module_name in
    let special_builtin_support =
      Option.map ~f:Module.Name.of_string lib.special_builtin_support
    in
    { lib with root_module; main_module_name; special_builtin_support }
  ;;

  let local_libraries =
    [ { path = "vendor/csexp/src"
      ; main_module_name = Some "Csexp"
      ; include_subdirs = No
      ; special_builtin_support = None
      ; root_module = None
      }
    ; { path = "vendor/pp/src"
      ; main_module_name = Some "Pp"
      ; include_subdirs = No
      ; special_builtin_support = None
      ; root_module = None
      }
    ; { path = "vendor/re/src"
      ; main_module_name = Some "Re"
      ; include_subdirs = No
      ; special_builtin_support = None
      ; root_module = None
      }
    ]
    @ Libs.local_libraries
    |> List.map ~f:make_lib
  ;;

  let dune_exe = Module.Name.of_string "Dune_exe"
  let main = { (make_lib Libs.main) with main_module_name = Some dune_exe }
end

type task =
  { target : string * string
  ; external_libraries : string list
  ; local_libraries : Module.Name.t library list
  }

let task =
  { target =
      ( "dune"
      , [ Libs.dune_exe; Module.Name.of_string "Main" ]
        |> List.rev
        |> Module.Path.of_list
        |> Module.Path.to_obj
        |> Module.Obj.to_fname ~kind:`Ml )
  ; external_libraries = Libs.external_libraries
  ; local_libraries = Libs.local_libraries
  }
;;

module Mode = struct
  type t =
    | Byte
    | Native
end

module Config : sig
  val compiler : string
  val ocamldep : string
  val ocamllex : string
  val mode : Mode.t
  val ocaml_archive_ext : string
  val unix_library_flags : string list

  type t

  val ocaml_config : unit -> t Fiber.t
  val set_child_runtime_defaults : t -> unit
  val ext_obj : t -> string
  val ccomp_type : t -> Ccomp.t
  val word_size : t -> Word_size.t
  val os_type : t -> Os_type.t
  val architecture : t -> Arch.t
  val system : t -> string
  val standard_library : t -> string
  val ocamlc_c_flags : t -> string list
  val c_compiler : t -> string * string list
end = struct
  let prog_not_found prog = fatal "Program %s not found in PATH" prog

  let best_prog dir prog =
    let fn = dir ^/ prog ^ ".opt" ^ Bin.exe in
    if Sys.file_exists fn
    then Some fn
    else (
      let fn = dir ^/ prog ^ Bin.exe in
      if Sys.file_exists fn then Some fn else None)
  ;;

  let find_prog prog = Bin.find_prog ~f:(fun dir -> best_prog dir prog)

  let get_prog dir prog =
    match best_prog dir prog with
    | None -> prog_not_found prog
    | Some fn -> fn
  ;;

  let bin_dir, ocamlc =
    if secondary
    then (
      let s =
        Process.run_and_capture
          "ocamlfind"
          [ "-toolchain"; "secondary"; "query"; "ocaml" ]
        |> Fiber.run
      in
      match String.split_lines s with
      | [] | _ :: _ :: _ -> fatal "Unexpected output locating secondary compiler"
      | [ bin_dir ] ->
        (match best_prog bin_dir "ocamlc" with
         | None -> fatal "Failed to locate secondary ocamlc"
         | Some x -> bin_dir, x))
    else (
      match find_prog "ocamlc" with
      | None -> prog_not_found "ocamlc"
      | Some x -> x)
  ;;

  let ocamllex = get_prog bin_dir "ocamllex"
  let ocamldep = get_prog bin_dir "ocamldep"

  let compiler, mode, ocaml_archive_ext =
    match force_byte_compilation, best_prog bin_dir "ocamlopt" with
    | true, _ | _, None -> ocamlc, Mode.Byte, ".cma"
    | false, Some path -> path, Mode.Native, ".cmxa"
  ;;

  let unix_library_flags = if Libs.ocaml_version >= (5, 0) then [ "-I"; "+unix" ] else []

  type t = string String.Map.t

  let ocaml_config () =
    Process.run_and_capture ocamlc [ "-config" ]
    >>| String.split_lines
    >>| List.fold_left ~init:String.Map.empty ~f:(fun acc line ->
      match String.lsplit2 line ~on:':' with
      | Some (key, data) -> String.Map.add ~key ~data:(String.trim data) acc
      | None ->
        fatal "invalid line in output of 'ocamlc -config': %s" (String.escaped line))
  ;;

  let set_child_runtime_defaults t =
    match Sys.getenv_opt "OCAMLRUNPARAM", Sys.getenv_opt "CAMLRUNPARAM" with
    | Some _, _ | _, Some _ -> ()
    | None, None ->
      let version =
        Scanf.sscanf (String.Map.find "version" t) "%d.%d.%d" (fun a b c -> a, b, c)
      in
      let word_size = int_of_string (String.Map.find "word_size" t) in
      Unix.putenv
        "OCAMLRUNPARAM"
        (Compiler_gc.runparam
           ~word_size
           ~use_small_heap_limit:(Compiler_gc.supports_small_heap_limit version))
  ;;

  let ext_obj t = String.Map.find_opt "ext_obj" t |> Option.value ~default:".o"
  let ccomp_type t = String.Map.find "ccomp_type" t |> Ccomp.of_string
  let word_size t = String.Map.find "word_size" t |> Word_size.of_string
  let os_type t = String.Map.find "os_type" t |> Os_type.of_string
  let architecture t = String.Map.find "architecture" t |> Arch.of_string
  let system t = String.Map.find "system" t
  let standard_library t = String.Map.find "standard_library" t

  let split_words s =
    String.map s ~f:(function
      | '\t' -> ' '
      | c -> c)
    |> String.split_on_char ~sep:' '
    |> List.filter ~f:(fun s -> s <> "")
  ;;

  let ocamlc_c_flags t =
    let words key =
      String.Map.find_opt key t |> Option.map ~f:split_words |> Option.value ~default:[]
    in
    words "ocamlc_cflags" @ words "ocamlc_cppflags"
  ;;

  let c_compiler t =
    match String.Map.find "c_compiler" t |> split_words with
    | [] -> fatal "c_compiler is empty in ocamlc -config"
    | prog :: args -> prog, args
  ;;
end

let insert_header fn ~header =
  match header with
  | "" -> ()
  | h ->
    let s = Io.read_file fn in
    Io.with_file_out ~must_overwrite:true fn ~f:(fun oc ->
      output_string oc h;
      output_string oc s)
;;

let copy_lexer ~header src dst =
  let dst = Filename.remove_extension dst ^ ".ml" in
  let+ () = Process.run Config.ocamllex [ "-ml"; "-q"; "-o"; dst; src ] in
  insert_header dst ~header
;;

(** {2 Handling of the dune-build-info library} *)

(** {2 Preparation of library files} *)
module Build_info = struct
  let has_git_dir () =
    match Unix.stat ".git" with
    | { st_kind = S_DIR; _ } -> true
    | _ | (exception Unix.Unix_error (_, _, _)) -> false
  ;;

  let get_version () =
    match
      match Io.read_lines "dune-project" with
      | exception _ -> None
      | lines ->
        List.find_map lines ~f:(fun line ->
          match Scanf.sscanf line "(version %[^)])" (fun v -> v) with
          | exception _ -> None
          | v -> Some v)
    with
    | Some _ as s -> Fiber.return s
    | None ->
      if not (has_git_dir ())
      then Fiber.return None
      else (
        match
          Bin.find_prog ~f:(fun dir ->
            let git = Filename.concat dir "git" in
            Bin.or_exe git)
        with
        | None -> Fiber.return None
        | Some (_, git) ->
          Process.try_run_and_capture
            git
            [ "describe"; "--always"; "--dirty"; "--abbrev=7" ]
          >>| Option.map ~f:String.trim)
  ;;

  let gen_data_module oc =
    let pr fmt = fprintf oc fmt in
    let prlist name l ~f =
      match l with
      | [] -> pr "let %s = []\n" name
      | x :: l ->
        pr "let %s =\n" name;
        pr "  [ ";
        f x;
        List.iter l ~f:(fun x ->
          pr "  ; ";
          f x);
        pr "  ]\n"
    in
    let+ version = get_version () in
    pr
      "let version = %s\n"
      (match version with
       | None -> "None"
       | Some v -> sprintf "Some %S" v);
    pr "\n";
    let libs =
      List.map task.local_libraries ~f:(fun (lib : _ library) -> lib.path, "version")
      @ List.map task.external_libraries ~f:(fun name ->
        name, {|Some "[distributed with OCaml]"|})
      |> List.sort ~cmp:(fun (a, _) (b, _) -> String.compare a b)
    in
    prlist "statically_linked_libraries" libs ~f:(fun (name, v) -> pr "%S, %s\n" name v)
  ;;
end

module File_kind = struct
  type asm =
    { syntax : [ `Gas | `Intel ]
    ; arch : Arch.t option
    ; os : [ `Win | `Unix ] option
    ; assembler : [ `C_comp | `Msvc_asm ]
    }

  type c = { arch : Arch.t option }

  type ml =
    { kind : [ `Ml | `Mli | `Mll ]
    ; name : Module.Name.t
    ; module_path : Module.Path.t
    ; obj : Module.Obj.t
    }

  type t =
    | Header
    | C of c
    | Asm of asm
    | Ml of ml

  let analyse module_path dn fn ~group_interface_rename =
    let fname, ext =
      let i =
        try String.index fn '.' with
        | Not_found -> String.length fn
      in
      let fname = String.sub fn ~pos:0 ~len:i in
      let ext = String.sub fn ~pos:i ~len:(String.length fn - i) in
      fname, ext
    in
    let name =
      lazy
        (let fname =
           match group_interface_rename with
           | Some (source_name, public_name)
             when String.equal
                    (String.capitalize_ascii fname)
                    (String.capitalize_ascii source_name) -> public_name
           | None | Some _ -> fname
         in
         Module.Name.of_fname fname)
    in
    let module_path =
      lazy
        (Lazy.force name :: List.map ~f:Module.Name.of_fname module_path
         |> Module.Path.of_list)
    in
    match ext with
    | ".S" | ".asm" ->
      let syntax = if ext = ".S" then `Gas else `Intel in
      let os, arch, assembler =
        let fn = Filename.remove_extension fn in
        let check suffix = String.ends_with fn ~suffix in
        if check "x86-64_unix"
        then Some `Unix, Some `amd64, `C_comp
        else if check "x86-64_windows_gnu"
        then Some `Win, Some `amd64, `C_comp
        else if check "x86-64_windows_msvc"
        then Some `Win, Some `amd64, `Msvc_asm
        else None, None, `C_comp
      in
      Some (Asm { syntax; arch; os; assembler })
    | ".c" ->
      let arch = if String.ends_with fn ~suffix:"_neon.c" then Some `arm64 else None in
      Some (C { arch })
    | ".h" -> Some Header
    | ".defaults.ml" ->
      let fn' = fname ^ ".ml" in
      if Sys.file_exists (dn ^/ fn')
      then None
      else (
        let module_path = Lazy.force module_path in
        let obj = Module.Path.to_obj module_path in
        Some (Ml { kind = `Ml; name = Lazy.force name; module_path; obj }))
    | ext ->
      Ml_kind.of_ext ext
      |> Option.map ~f:(fun kind ->
        let module_path = Lazy.force module_path in
        let obj = Module.Path.to_obj module_path in
        Ml { kind; name = Lazy.force name; module_path; obj })
  ;;
end

module Source = struct
  type 'a t =
    { file : string
    ; kind : 'a
    }

  type c_file =
    { name : string
    ; flags : string list
    }

  type asm_file =
    { assembler : [ `C_comp | `Msvc_asm ]
    ; flags : string list
    ; out_file : string
    }

  let mangle_filename ({ file; kind } : File_kind.t t) =
    match kind with
    | Asm _ | C _ | Header -> Filename.basename file
    | Ml { kind; name = _; module_path = _; obj } ->
      let kind =
        match kind with
        | `Mli -> `Mli
        | _ -> `Ml
      in
      Module.Obj.to_fname ~kind obj
  ;;
end

let gen_module oc bindings =
  List.iter bindings ~f:(fun (lhs, rhs) ->
    fprintf oc "module %s = %s\n" (Module.Name.to_string lhs) (Module.Name.to_string rhs))
;;

let gen_opens modules =
  List.map modules ~f:(fun m -> Module.Name.to_string m |> sprintf "open! %s\n")
  |> String.concat ~sep:""
;;

module Group = struct
  type singleton =
    { obj : Module.Obj.t
    ; name : Module.Name.t
    }

  type wrapped =
    { alias : Module.Obj.t
    ; modules : node Module.Name.Map.t
    ; path : Module.Path.t
    ; aliased : node Module.Name.Map.t
    ; intf : [ `Alias | `Node of node ]
    }

  and node =
    | Singleton of singleton
    | Wrapped of wrapped

  type t = node Module.Name.Map.t

  let rec find_groups t names acc =
    match names with
    | [] -> acc
    | name :: path ->
      (match Module.Name.Map.find_opt name t with
       | None -> acc
       | Some (Singleton n) ->
         let g = Module.Name.Map.singleton n.name (Singleton n) in
         g :: acc
       | Some (Wrapped w) ->
         let acc = w.modules :: acc in
         find_groups w.modules path acc)
  ;;

  let find_groups t p = find_groups t (List.rev (Module.Path.to_list p)) [ t ]
  let singleton name obj : singleton = { name; obj }

  let generate_alias { modules = _; path = _; alias; aliased; intf = _ } =
    let fn = Module.Obj.to_fname ~kind:`Ml alias in
    Io.with_file_out (build_dir ^/ fn) ~f:(fun oc ->
      Module.Name.Map.to_list aliased
      |> List.rev_map ~f:(fun (name, m) ->
        let obj =
          match m with
          | Singleton { obj; name = _ } -> obj
          | Wrapped { alias = _; modules = _; path; aliased = _; intf = _ } ->
            Module.Path.to_obj path
        in
        name, Module.Obj.to_name obj)
      |> gen_module oc);
    fn
  ;;

  let rec generate_aliases_node node acc =
    match node with
    | Singleton _ -> acc
    | Wrapped w ->
      let acc = generate_alias w :: acc in
      generate_aliases w.modules acc

  and generate_aliases (m : node Module.Name.Map.t) (acc : string list) =
    Module.Name.Map.fold ~init:acc m ~f:(fun ~key:_ ~(data : node) acc ->
      generate_aliases_node data acc)
  ;;

  let generate_aliases t = generate_aliases t []

  let merge_all ts =
    List.fold_left ts ~init:Module.Name.Map.empty ~f:(fun acc t ->
      Module.Name.Map.union acc t ~f:(fun name _ _ ->
        failwith
          (sprintf
             "libraries with the same top level module name: %s"
             (Module.Name.to_string name))))
  ;;

  let rec make names (modules : File_kind.ml Module.Name.Trie.t) : node =
    let name = List.hd names in
    let path = Module.Path.of_list names in
    match
      if Module.Name.Map.is_singleton modules
      then (
        let name, first = Module.Name.Map.choose modules in
        match first with
        | Node m when Module.Path.is_intf_module path name -> Some (singleton name m.obj)
        | _ -> None)
      else None
    with
    | Some m -> Singleton m
    | None ->
      let modules : node Module.Name.Map.t =
        Module.Name.Map.mapi modules ~f:(fun name (node : _ Module.Name.Trie.node) ->
          match node with
          | Node (s : File_kind.ml) -> Singleton (singleton s.name s.obj)
          | Tree modules ->
            let names = name :: names in
            make names modules)
      in
      let alias =
        (if Module.Name.Map.mem name modules then Module.Path.alias_suffix path else path)
        |> Module.Path.to_obj
      in
      let intf =
        match Module.Name.Map.find_opt name modules with
        | None -> `Alias
        | Some s -> `Node s
      in
      let aliased = Module.Name.Map.remove name modules in
      Wrapped { alias; modules; path; aliased; intf }
  ;;

  let make (modules : File_kind.ml Module.Name.Trie.t) : t =
    Module.Name.Map.mapi modules ~f:(fun name (trie : _ Module.Name.Trie.node) ->
      match trie with
      | Node (m : File_kind.ml) -> Singleton (singleton m.name m.obj)
      | Tree modules -> make [ name ] modules)
  ;;
end

(* Keep compiler/link flags in sync with vendor/libgit2/flags/dune and
   src/dune_git2/dune. Vendored libgit2 files and Dune_git2's C stubs are
   compiled directly with the C compiler (via the [asm_files] path) because
   vendor/libgit2 subdirectories share duplicate basenames such as [thread.c]
   and vendored headers must precede system include flags. *)
module Libgit2 = struct
  let vendor_path = "vendor/libgit2"
  let bindings_path = "src/dune_git2"

  let abs_of_rel rel =
    String.split_on_char ~sep:'/' rel |> List.fold_left ~init:initial_cwd ~f:( ^/ )
  ;;

  let root = abs_of_rel vendor_path
  let bindings_dir = abs_of_rel bindings_path
  let include_dir = root ^/ "include"
  let zlib_dir = root ^/ "deps" ^/ "zlib"
  let src_dir = root ^/ "src"
  let libgit2_src_dir = src_dir ^/ "libgit2"
  let util_src_dir = src_dir ^/ "util"
  let libgit2_inc_dirs = [ include_dir; util_src_dir; libgit2_src_dir; zlib_dir ]

  let warning_flag = function
    | `Msvc -> "/w"
    | `Other -> "-w"
  ;;

  let common_c_flags ~ccomp_type ~os_type =
    let extra =
      match ccomp_type, os_type with
      | `Msvc, _ ->
        [ "-DWIN32"
        ; "-D_WIN32_WINNT=0x0600"
        ; "-D_CRT_SECURE_NO_DEPRECATE"
        ; "-D_CRT_NONSTDC_NO_DEPRECATE"
        ; "-D_SCL_SECURE_NO_WARNINGS"
        ]
      | `Other, `Win32 ->
        [ "-DWIN32"; "-D_WIN32_WINNT=0x0600"; "-D__USE_MINGW_ANSI_STDIO=1" ]
      | `Other, _ -> [ "-D_GNU_SOURCE"; "-D_FILE_OFFSET_BITS=64" ]
    in
    warning_flag ccomp_type :: "-DZ_PREFIX" :: extra
  ;;

  let compile_c ~ccomp_type ~os_type ~c_flags ~inc_dirs ~group_flags ~out_file src =
    let cc_path = cc_path ~ccomp_type ~os_type in
    let inc_flags = List.concat_map inc_dirs ~f:(fun dir -> [ "-I"; cc_path dir ]) in
    let src = cc_path src in
    let out_arg =
      match ccomp_type with
      | `Msvc -> [ "/Fo" ^ out_file; "/c"; src ]
      | `Other -> [ "-o"; out_file; "-c"; src ]
    in
    { Source.assembler = `C_comp
    ; out_file
    ; flags = inc_flags @ c_flags @ group_flags @ out_arg
    }
  ;;

  let vendor_c_files ~ext_obj ~ccomp_type ~os_type ~c_flags =
    let skip_platform =
      match os_type with
      | `Win32 -> "unix"
      | `Unix | `Cygwin -> "win32"
    in
    let rec walk ~inc_dirs ~group_flags ~prefix dir =
      Io.readdir dir
      |> List.concat_map ~f:(fun fn ->
        let path = dir ^/ fn in
        if Sys.is_directory path
        then
          if String.equal fn skip_platform
          then []
          else walk ~inc_dirs ~group_flags ~prefix:(prefix ^ "_" ^ fn) path
        else if Filename.extension fn = ".c" && fn <> "empty.c"
        then (
          let out_file = prefix ^ "_" ^ Filename.chop_extension fn ^ ext_obj in
          [ compile_c ~ccomp_type ~os_type ~c_flags ~inc_dirs ~group_flags ~out_file path
          ])
        else [])
    in
    walk
      ~inc_dirs:[ zlib_dir ]
      ~group_flags:[ warning_flag ccomp_type; "-DZ_PREFIX"; "-DNO_GZIP" ]
      ~prefix:"vendor_libgit2_zlib"
      zlib_dir
    @ walk
        ~inc_dirs:libgit2_inc_dirs
        ~group_flags:(common_c_flags ~ccomp_type ~os_type)
        ~prefix:"vendor_libgit2_src"
        src_dir
  ;;

  let binding_c_files ~ext_obj ~ccomp_type ~os_type ~stdlib ~c_flags =
    let compile ~inc_dirs ~group_flags name =
      compile_c
        ~ccomp_type
        ~os_type
        ~c_flags
        ~inc_dirs
        ~group_flags
        ~out_file:(name ^ ext_obj)
        (bindings_dir ^/ name ^ ".c")
    in
    [ compile
        ~inc_dirs:[ include_dir; bindings_dir; stdlib ]
        ~group_flags:[]
        "dune_git2_stubs"
    ; compile
        ~inc_dirs:(bindings_dir :: libgit2_inc_dirs)
        ~group_flags:(common_c_flags ~ccomp_type ~os_type)
        "dune_git2_config"
    ]
  ;;
end

module Library = struct
  let rec merge_sources left right =
    String.Map.union left right ~f:(fun _key (left : _ String.Trie.node) right ->
      match left, right with
      | Node _, _ -> Some left
      | Tree left, Tree right -> Some (Tree (merge_sources left right))
      | Tree _, Node _ -> Some left)
  ;;

  (* Collect source files *)
  let scan ~module_path ~dir ~include_subdirs =
    let rec drop_prefix path prefix =
      match path, prefix with
      | path, [] -> Some path
      | p :: path, prefix :: prefixes when String.equal p prefix ->
        drop_prefix path prefixes
      | [], _ :: _ | _ :: _, _ :: _ -> None
    in
    let translate path =
      match include_subdirs with
      | No | Unqualified -> path
      | Qualified dirs ->
        List.fold_left dirs ~init:None ~f:(fun best (src, dst) ->
          match drop_prefix path src with
          | None -> best
          | Some rest ->
            let length = List.length src in
            (match best with
             | None -> Some (length, dst, rest)
             | Some (best_length, _, _) when length > best_length ->
               Some (length, dst, rest)
             | Some _ -> best))
        |> (function
         | None -> path
         | Some (_, dst, rest) -> dst @ rest)
    in
    let rec collect dir path sources =
      let logical_path = translate path in
      let file_module_path, group_interface_rename =
        match include_subdirs, List.rev logical_path with
        | Qualified _, (public_name :: _ as names) ->
          names @ module_path, Some (Filename.basename dir, public_name)
        | (No | Unqualified | Qualified _), [] | (No | Unqualified), _ :: _ ->
          module_path, None
      in
      List.fold_left (Io.readdir dir) ~init:sources ~f:(fun sources fn ->
        let file = Filename.concat dir fn in
        if Sys.is_directory file
        then (
          match include_subdirs with
          | No -> sources
          | Unqualified | Qualified _ -> collect file (path @ [ fn ]) sources)
        else (
          match File_kind.analyse file_module_path dir fn ~group_interface_rename with
          | None -> sources
          | Some kind ->
            let key =
              match kind with
              | File_kind.Ml m ->
                let pos = String.index fn '.' in
                let name = String.sub fn ~pos:0 ~len:pos |> String.capitalize_ascii in
                let renamed = Module.Name.to_string m.name in
                if String.equal name renamed
                then fn
                else renamed ^ String.sub fn ~pos ~len:(String.length fn - pos)
              | Asm _ | Header | C _ -> fn
            in
            String.Trie.add_exn sources (logical_path @ [ key ]) { Source.file; kind }))
    in
    collect dir [] String.Trie.empty
  ;;

  let copy_only_vendor_c_file file = Filename.basename file <> "ev.c"

  (* Bootstrap does not evaluate [copy_files], so [lev] must explicitly pull
     in the vendored C sources and headers that live next to [src]. We only
     compile [ev.c]; the other vendored [.c] files are conditionally included
     by [ev.c] and must only be copied into the boot directory. *)
  let extra_sources ~dir =
    match dir with
    | "src/lev/src" ->
      let vendor_dir = Filename.dirname dir ^/ "vendor" in
      if Sys.file_exists vendor_dir && Sys.is_directory vendor_dir
      then
        scan ~module_path:[] ~dir:vendor_dir ~include_subdirs:No
        |> String.Trie.map ~f:(fun (source : File_kind.t Source.t) ->
          match source.kind with
          | File_kind.C _ when copy_only_vendor_c_file source.file ->
            { source with kind = File_kind.Header }
          | _ -> source)
      else String.Trie.empty
    | _ -> String.Trie.empty
  ;;

  module Conv = Trie.Conv (String.Trie) (Module.Name.Trie)

  let modules
        sources
        ~namespace
        ~(include_subdirs : include_subdirs)
        ~build_info_module
        ~root_module
    =
    let sources =
      let sources =
        let cons_opt (what : File_kind.ml option) trie =
          match what with
          | None -> trie
          | Some x -> String.Trie.add_exn trie [ Module.Name.to_fname x.name ~kind:`Ml ] x
        in
        String.Trie.filter_map sources ~f:(fun { Source.file = _; kind } ->
          match (kind : File_kind.t) with
          | Asm _ | Header | C _ -> None
          | Ml module_ -> Some module_)
        |> cons_opt build_info_module
        |> cons_opt root_module
      in
      match include_subdirs with
      | Qualified _ -> Conv.conv sources ~node:(fun x -> Some x) ~key:Module.Name.of_fname
      | No | Unqualified ->
        String.Trie.to_list sources
        |> List.rev_map ~f:(fun (m : File_kind.ml) -> m.name, Module.Name.Trie.Node m)
        |> Module.Name.Map.of_list_reduce ~f:(fun x _ -> x)
    in
    match namespace with
    | None -> sources
    | Some s -> Module.Name.Map.singleton s (Module.Name.Trie.Tree sources)
  ;;

  type t =
    { ocaml_files : string list
    ; alias_files : string list
    ; c_files : Source.c_file list
    ; asm_files : Source.asm_file list
    ; group : Group.t
    ; root_module : string option
    ; path_by_obj : Module.Path.t Module.Obj.Map.t
    }

  let is_target_arch ~architecture (arch : Arch.t option) =
    match arch with
    | None -> true
    | Some arch -> architecture = arch
  ;;

  let keep_asm
        { File_kind.syntax; arch; os; assembler = _ }
        ~ccomp_type
        ~architecture
        ~os_type
    =
    (match os with
     | Some `Unix -> os_type = `Unix
     | Some `Win -> os_type = `Win32
     | None -> true)
    && (match syntax, ccomp_type with
        | `Intel, `Msvc -> true
        | `Gas, `Msvc -> false
        | `Gas, _ -> true
        | `Intel, _ -> false)
    && is_target_arch ~architecture arch
  ;;

  let keep_c { File_kind.arch } ~architecture = is_target_arch ~architecture arch

  let make_c ~fn ~os_type ~word_size ~ccomp_type =
    let flags =
      match fn, ccomp_type, os_type, word_size with
      | (fn, _, `Cygwin, _ | fn, _, _, `Thirty_two)
        when String.starts_with ~prefix:"blake3_" fn ->
        [ "-DBLAKE3_NO_SSE2"
        ; "-DBLAKE3_NO_SSE41"
        ; "-DBLAKE3_NO_AVX2"
        ; "-DBLAKE3_NO_AVX512"
        ]
      | "lmdb_stubs.c", `Msvc, `Win32, _ -> [ "-I ."; "/wd5287" ]
      | "lmdb_stubs.c", _, _, _ -> [ "-I ." ]
      | "mdb.c", `Msvc, `Win32, _ -> [ "/wd4333"; "/wd4172" ]
      | "mdb.c", `Other, `Win32, _ -> [ "-Wno-return-local-addr" ]
      | "ev.c", `Msvc, _, _ -> [ "/w" ]
      | "ev.c", _, _, _ -> [ "-w" ]
      | _, _, _, _ -> []
    in
    { Source.flags; name = fn }
  ;;

  let gen_build_info_module (ml : File_kind.ml) =
    let src =
      let fn = Module.Name.to_fname ml.name ~kind:`Ml in
      { Source.file = fn; kind = File_kind.Ml ml }
    in
    let mangled = Source.mangle_filename src in
    let oc = Io.open_out (build_dir ^/ mangled) in
    let+ () = Build_info.gen_data_module oc in
    close_out oc;
    src, mangled
  ;;

  let process_source_file ~header ({ Source.file = fn; kind } as source) =
    let mangled = Source.mangle_filename source in
    let dst = build_dir ^/ mangled in
    match kind with
    | Asm _ ->
      Io.copy fn dst;
      Fiber.return [ mangled ]
    | Header | C _ ->
      Io.copy_with_directive ~directive:"line" fn dst;
      Fiber.return [ mangled ]
    | Ml { kind = `Mli; _ } ->
      Io.copy_with_header ~pp:false ~header fn dst;
      Fiber.return [ mangled ]
    | Ml { kind = `Ml; _ } ->
      Io.copy_with_header ~pp:true ~header fn dst;
      Fiber.return [ mangled ]
    | Ml { kind = `Mll; _ } -> copy_lexer fn dst ~header >>> Fiber.return [ mangled ]
  ;;

  let make_asm ~ext_obj ~fn (asm : File_kind.asm) =
    let out_file = Filename.chop_extension fn ^ ext_obj in
    { Source.flags =
        (match asm.assembler with
         | `C_comp -> [ "-c"; fn; "-o"; out_file ]
         | `Msvc_asm -> [ "/nologo"; "/quiet"; "/Fo" ^ out_file; "/c"; fn ])
    ; assembler = asm.assembler
    ; out_file
    }
  ;;

  let with_namespace ~namespace path =
    match namespace with
    | None -> path
    | Some prefix -> Module.Path.namespace path ~prefix
  ;;

  let header_by_file =
    let rec wrapped (modules : Group.wrapped) name path =
      modules.alias
      ::
      (match Module.Name.Map.find_opt name modules.modules with
       | None -> []
       | Some w -> node w path)
    and group (g : Group.t) name (path : Module.Name.t list) =
      match Module.Name.Map.find_opt name g with
      | None -> []
      | Some n -> node n path
    and node (n : Group.node) path =
      match n with
      | Singleton _ -> []
      | Wrapped w -> unpath path (wrapped w)
    and unpath path k =
      match path with
      | [] -> []
      | p :: xs -> k p xs
    in
    fun (source : _ Source.t) (g : Group.t) ->
      match source.kind with
      | File_kind.Ml m ->
        let comps = Module.Path.to_list m.module_path |> List.rev in
        let comps = unpath comps (group g) in
        List.map comps ~f:Module.Obj.to_name |> gen_opens
      | _ -> ""
  ;;

  let process
        { path = dir
        ; main_module_name = namespace
        ; include_subdirs
        ; special_builtin_support = build_info_module
        ; root_module
        }
        ~ext_obj
        ~ccomp_type
        ~architecture
        ~word_size
        ~os_type
        ~stdlib
        ~c_flags
    =
    let with_namespace name = with_namespace ~namespace (Module.Path.of_name name) in
    let build_info_module =
      Option.map build_info_module ~f:(fun name ->
        let module_path = with_namespace name in
        let obj = Module.Path.to_obj module_path in
        { File_kind.kind = `Ml; name; module_path; obj })
    in
    let root_module =
      Option.map root_module ~f:(fun { name; entries } ->
        let module_path = with_namespace name in
        let obj = Module.Path.to_obj module_path in
        { File_kind.kind = `Ml; name; module_path; obj }, entries)
    in
    let user_written_sources =
      let module_path =
        match namespace with
        | None -> []
        | Some x -> [ Module.Name.to_string x ]
      in
      let sources =
        merge_sources (scan ~module_path ~dir ~include_subdirs) (extra_sources ~dir)
      in
      if String.equal dir Libgit2.bindings_path
      then
        String.Trie.filter_map sources ~f:(fun source ->
          match source.kind with
          | C _ | Header -> None
          | Ml _ | Asm _ -> Some source)
      else sources
    in
    let modules, path_by_obj =
      let root_module = Option.map root_module ~f:fst in
      let trie =
        modules
          ~namespace
          ~include_subdirs
          ~build_info_module
          ~root_module
          user_written_sources
      in
      let path_by_obj =
        Module.Name.Trie.fold trie ~init:[] ~f:(fun m acc ->
          (m.obj, m.module_path) :: acc)
        |> Module.Obj.Map.of_list
      in
      Group.make trie, path_by_obj
    in
    let+ files, build_info_file =
      Fiber.fork_and_join
        (fun () ->
           String.Trie.to_list user_written_sources
           |> Fiber.parallel_map ~f:(fun file ->
             let header = header_by_file file modules in
             process_source_file ~header file >>| List.map ~f:(fun x -> file, x))
           >>| List.concat)
        (fun () ->
           match build_info_module with
           | None -> Fiber.return None
           | Some m ->
             let+ src, mangled = gen_build_info_module m in
             Some (src, mangled))
    in
    let root_module =
      Option.map root_module ~f:(fun (m, entries) ->
        let src =
          let fn = Module.Name.to_fname m.name ~kind:`Ml in
          { Source.file = fn; kind = File_kind.Ml m }
        in
        let mangled = Source.mangle_filename src in
        Io.with_file_out (build_dir ^/ mangled) ~f:(fun oc ->
          List.map entries ~f:(fun entry -> entry, entry) |> gen_module oc);
        src, mangled)
    in
    let alias_files = Group.generate_aliases modules in
    let c_files, ocaml_files, asm_files =
      List.cons_opt build_info_file files
      |> List.cons_opt root_module
      |> List.partition_map_skip ~f:(fun ((src : File_kind.t Source.t), fn) ->
        match src.kind with
        | C c ->
          if keep_c c ~architecture
          then `Left (make_c ~fn ~os_type ~word_size ~ccomp_type)
          else `Skip
        | Ml _ -> `Middle fn
        | Header -> `Skip
        | Asm asm ->
          if keep_asm asm ~ccomp_type ~architecture ~os_type
          then `Right (make_asm ~ext_obj ~fn asm)
          else `Skip)
    in
    let asm_files =
      if String.equal dir Libgit2.vendor_path
      then Libgit2.vendor_c_files ~ext_obj ~ccomp_type ~os_type ~c_flags @ asm_files
      else if String.equal dir Libgit2.bindings_path
      then
        Libgit2.binding_c_files ~ext_obj ~ccomp_type ~os_type ~stdlib ~c_flags @ asm_files
      else asm_files
    in
    let root_module = Option.map root_module ~f:snd in
    { ocaml_files
    ; alias_files
    ; c_files
    ; asm_files
    ; group = modules
    ; root_module
    ; path_by_obj
    }
  ;;
end

module Dep = struct
  type 'dep t =
    { file : string
    ; deps : 'dep list
    }

  let empty file = { file; deps = [] }
end

let ocamldep args =
  Process.run_and_capture Config.ocamldep ("-modules" :: args) ~cwd:build_dir
  >>| String.split_lines
  >>| List.map ~f:(fun line ->
    let colon = String.index line ':' in
    let filename = String.sub line ~pos:0 ~len:colon in
    let modules =
      if colon = String.length line - 1
      then []
      else
        String.sub line ~pos:(colon + 2) ~len:(String.length line - colon - 2)
        |> String.split_on_char ~sep:' '
        |> List.map ~f:Module.Name.of_string
    in
    { Dep.file = filename; deps = modules })
  >>| List.sort ~cmp:compare
;;

let ccopt x = [ "-ccopt"; x ]

let rec dep_of_node path (n : Group.node) =
  match n with
  | Singleton s -> [ s.obj ]
  | Wrapped w -> dep_of_wrapped path w

and dep_of_wrapped path (w : Group.wrapped) =
  if Module.Path.is_prefix path ~prefix:w.path
  then []
  else (
    match w.intf with
    | `Node n -> dep_of_node path n
    | `Alias ->
      w.alias
      :: (Module.Name.Map.to_list w.aliased
          |> List.concat_map ~f:(fun (_, (m : Group.node)) -> dep_of_node path m)))
;;

let convert_dependencies ~alias_modules ~all_source_files ~groups ~path { Dep.file; deps }
  =
  let is_mli = String.ends_with ~suffix:".mli" file in
  let convert_module module_name =
    List.find_map groups ~f:(fun (g : Group.t) ->
      match Module.Name.Map.find_opt module_name g with
      | None -> None
      | Some n -> Some (dep_of_node path n))
    |> Option.value ~default:[]
    |> List.concat_map ~f:(fun obj_name ->
      let ml = Module.Obj.to_fname obj_name ~kind:`Ml in
      let mli = Module.Obj.to_fname obj_name ~kind:`Mli in
      if Filename.chop_extension ml = Filename.chop_extension file
      then (* Self-reference *)
        []
      else if String.Set.mem mli all_source_files
      then
        if (not is_mli) && String.Set.mem ml all_source_files
        then (* We need to build the .ml for inlining info *)
          [ mli; ml ]
        else (* .mli files never depend on .ml files *)
          [ mli ]
      else if String.Set.mem ml all_source_files
      then [ (* If there's no .mli, then we must always depend on the .ml *) ml ]
      else (* This is a module coming from an external library *)
        [])
  in
  let deps =
    List.concat
      [ List.concat_map ~f:convert_module deps
      ; String.Map.find_opt file alias_modules |> Option.value ~default:[]
      ; (if (not is_mli) && String.Set.mem (file ^ "i") all_source_files
         then [ file ^ "i" ]
         else [])
      ]
  in
  { Dep.file; deps }
;;

let write_args file args =
  Io.with_file_out (build_dir ^/ file) ~f:(fun ch ->
    output_string ch (String.concat ~sep:"\n" args));
  [ "-args"; file ]
;;

let get_dependencies libraries =
  let+ deps =
    let alias_files =
      List.concat_map libraries ~f:(fun (lib : Library.t) -> lib.alias_files)
    in
    let all_source_files =
      List.concat_map libraries ~f:(fun (lib : Library.t) -> lib.ocaml_files)
    in
    let alias_files_by_sources =
      List.concat_map libraries ~f:(fun (lib : Library.t) ->
        List.rev_map lib.ocaml_files ~f:(fun ml -> ml, lib.alias_files))
      |> String.Map.of_list
    in
    let+ dependencies =
      let args = write_args "source_files" all_source_files in
      ocamldep args
    in
    let lib_by_file =
      List.concat_map libraries ~f:(fun (lib : Library.t) ->
        List.rev_map lib.ocaml_files ~f:(fun f -> f, lib))
      |> String.Map.of_list
    in
    let toplevel_modules =
      List.map libraries ~f:(fun (lib : Library.t) -> lib.group) |> Group.merge_all
    in
    let path_by_obj =
      List.fold_left libraries ~init:Module.Obj.Map.empty ~f:(fun acc (lib : Library.t) ->
        Module.Obj.Map.union ~f:(fun _ _ _ -> assert false) acc lib.path_by_obj)
    in
    List.concat
      [ (* Alias files have no dependencies *)
        List.rev_map alias_files ~f:Dep.empty
      ; (let all_source_files =
           List.fold_left
             alias_files
             ~init:(String.Set.of_list all_source_files)
             ~f:(fun acc fn -> String.Set.add fn acc)
         in
         List.rev_map dependencies ~f:(fun (dep : _ Dep.t) ->
           let module_path =
             let obj = Module.Name.of_fname dep.file |> Module.Obj.of_name in
             Module.Obj.Map.find obj path_by_obj |> Module.Path.parent
           in
           let groups =
             let groups = Group.find_groups toplevel_modules module_path in
             let lib = String.Map.find dep.file lib_by_file in
             if lib.root_module = Some dep.file
             then [ List.hd (List.rev groups) ]
             else groups
           in
           convert_dependencies
             ~path:module_path
             ~groups
             ~alias_modules:alias_files_by_sources
             ~all_source_files
             dep))
      ]
  in
  if debug
  then (
    eprintf "***** Dependencies *****\n";
    List.iter deps ~f:(fun { Dep.file = fn; deps } ->
      eprintf "%s: %s\n" fn (String.concat deps ~sep:" "));
    eprintf "**********\n");
  deps
;;

let assemble_libraries
      { local_libraries; target = _; external_libraries = _ }
      ~ext_obj
      ~ccomp_type
      ~architecture
      ~word_size
      ~os_type
      ~stdlib
      ~c_flags
  =
  (* In order to assemble all the sources in one place, the executables
       modules are also put in a namespace *)
  local_libraries @ [ Libs.main ]
  |> Fiber.parallel_map
       ~f:
         (Library.process
            ~ext_obj
            ~ccomp_type
            ~architecture
            ~word_size
            ~os_type
            ~stdlib
            ~c_flags)
;;

type status =
  | Not_started of { deps : string list }
  | Initializing
  | Started of unit Fiber.Future.t

let resolve_externals external_libraries =
  let external_libraries, external_includes =
    let convert = function
      | "threads" -> "threads" ^ Config.ocaml_archive_ext, [ "-I"; "+threads" ]
      | "unix" -> "unix" ^ Config.ocaml_archive_ext, Config.unix_library_flags
      | "runtime_events" ->
        "runtime_events" ^ Config.ocaml_archive_ext, [ "-I"; "+runtime_events" ]
      | s -> fatal "unhandled external library %s" s
    in
    List.map ~f:convert external_libraries |> List.split
  in
  let external_includes = List.concat external_includes in
  external_libraries, external_includes
;;

let sort_files dependencies ~main =
  let deps_by_file = Hashtbl.create (List.length dependencies) in
  List.iter dependencies ~f:(fun { Dep.file; deps } ->
    Hashtbl.add deps_by_file ~key:file ~data:deps);
  let seen = ref String.Set.empty in
  let res = ref [] in
  let rec loop file =
    if not (String.Set.mem file !seen)
    then (
      seen := String.Set.add file !seen;
      List.iter (Hashtbl.find deps_by_file file) ~f:loop;
      res := file :: !res)
  in
  loop (Filename.basename main);
  List.rev !res
;;

let common_build_args name ~external_includes ~external_libraries =
  List.concat
    [ [ "-o"; name ^ ".exe"; "-g" ]
    ; (match Config.mode with
       | Byte -> [ "-output-complete-exe" ]
       | Native -> [])
    ; external_includes
    ; external_libraries
    ]
;;

let allow_unstable_sources = [ "-alert"; "-unstable" ]

let ocaml_warnings =
  let warnings =
    [ (* Warning 49 [no-cmi-file]: no cmi file was found in path for module *)
      "-49"
    ; (* Warning 23: all the fields are explicitly listed in this record: the
        'with' clause is useless.

         In order to stay version independent, we use a trick with `with` by
         creating a dummy value and filling in the fields available in every
         OCaml version. forced_major_collections is the one missing in versions
         older than 4.12. We therefore disable warning 23 for our purposes. *)
      "-23"
    ; (* Warning 53 [misplaced-attribute]: the "alert" attribute cannot appear
        in this context

        Any .mli files that begin wtih [@@@alert] will cause the compiler to
        emit warning 53 due to the way we alias modules with an `open!`. It may
        be possible to use the command line flag `-open` instead, however this
        complicates dependency tracking so disabling this warning instead is
        suitable for our purposes. *)
      "-53"
    ]
  in
  [ "-w"; String.concat ~sep:"" warnings ]
;;

let build
      ~ext_obj
      ~c_compiler
      ~dependencies
      ~c_files
      ~asm_files
      ~build_flags
      ~link_flags
      { target = name, main; external_libraries; _ }
  =
  let table =
    let num_dependencies = List.length dependencies in
    Status_line.num_jobs := num_dependencies;
    Hashtbl.create num_dependencies
  in
  let external_libraries, external_includes = resolve_externals external_libraries in
  let rec build ~stack m =
    match Hashtbl.find table m with
    | exception Not_found -> fatal "file not found: %s" m
    | Initializing ->
      Format.eprintf "cycle:@.";
      List.iter stack ~f:(Format.eprintf "- %s@.");
      fatal "dependency cycle compiling %s" m
    | Started fut -> Fiber.Future.wait fut
    | Not_started { deps } ->
      let* fut =
        Hashtbl.replace table ~key:m ~data:Initializing;
        Fiber.fork (fun () ->
          let* () = Fiber.parallel_iter deps ~f:(build ~stack:(m :: stack)) in
          List.concat
            [ [ "-c"; "-g"; "-no-alias-deps" ]
            ; ocaml_warnings
            ; allow_unstable_sources
            ; external_includes
            ; [ m ]
            ]
          |> Process.run ~cwd:build_dir Config.compiler)
      in
      Hashtbl.replace table ~key:m ~data:(Started fut);
      let+ () = Fiber.Future.wait fut in
      incr Status_line.num_jobs_finished
  in
  List.iter dependencies ~f:(fun { Dep.file; deps } ->
    Hashtbl.add table ~key:file ~data:(Not_started { deps }));
  let* obj_files =
    Fiber.fork_and_join_unit
      (fun () -> build ~stack:[] (Filename.basename main))
      (fun () ->
         (Fiber.fork_and_join (fun () ->
            Fiber.parallel_map c_files ~f:(fun { Source.name = file; flags } ->
              let+ () =
                List.concat
                  [ [ "-c"; "-g" ]
                  ; external_includes
                  ; build_flags
                  ; [ file ]
                  ; List.concat_map flags ~f:ccopt
                  ]
                |> Process.run ~cwd:build_dir Config.compiler
              in
              Filename.chop_extension file ^ ext_obj)))
           (fun () ->
              Fiber.parallel_map
                asm_files
                ~f:(fun { Source.assembler; flags; out_file } ->
                  let prog, extra_flags =
                    match assembler with
                    | `C_comp -> c_compiler
                    | `Msvc_asm -> "ml64.exe", []
                  in
                  let+ () = Process.run ~cwd:build_dir prog (extra_flags @ flags) in
                  out_file))
         >>| fun (x, y) -> x @ y)
  in
  let args =
    let compiled_ml_files =
      let compiled_ml_ext =
        match Config.mode with
        | Byte -> ".cmo"
        | Native -> ".cmx"
      in
      sort_files dependencies ~main
      |> List.filter_map ~f:(fun fn ->
        match Filename.extension fn with
        | ".ml" -> Some (Filename.remove_extension fn ^ compiled_ml_ext)
        | _ -> None)
    in
    write_args "compiled_ml_files" compiled_ml_files
  in
  let () =
    let unused = ref [] in
    Hashtbl.iter table ~f:(fun ~key ~data ->
      match data with
      | Not_started _ -> unused := key :: !unused
      | _ -> ());
    match !unused with
    | [] -> ()
    | xs ->
      Format.eprintf "unused modules:@.";
      List.iter xs ~f:(fun m -> Format.eprintf "- %s@." m);
      failwith "unused modules found"
  in
  let obj_args =
    match obj_files with
    | [] -> []
    | _ -> write_args "obj_files" obj_files
  in
  List.concat
    [ common_build_args name ~external_includes ~external_libraries
    ; obj_args
    ; args
    ; link_flags
    ; (if static then ccopt "-static" else [])
    ; allow_unstable_sources
    ]
  |> Process.run ~cwd:build_dir Config.compiler
;;

let get_flags system xs =
  List.find_map xs ~f:(fun (set, f) -> if List.mem system ~set then Some f else None)
  |> Option.value ~default:[]
;;

let windows_system_values = [ "win32"; "win64"; "mingw"; "mingw64" ]

let build_flags =
  [ windows_system_values, List.concat_map ~f:ccopt [ "-D_UNICODE"; "-DUNICODE" ] ]
;;

let link_flags =
  let cclib x = [ "-cclib"; x ] in
  (* additional link flags keyed by the platform *)
  [ ( [ "macosx" ]
    , List.concat_map ~f:cclib [ "-framework CoreFoundation"; "-framework CoreServices" ]
    )
  ; ( windows_system_values
    , List.concat_map
        ~f:cclib
        [ "-lshell32"; "-lole32"; "-luuid"; "-ladvapi32"; "-lws2_32" ] )
  ; [ "beos" ], cclib "-lbsd" (* flags for Haiku *)
  ]
;;

(** {2 Bootstrap process} *)
let main () =
  (try Io.clear build_dir with
   | Sys_error _ -> ());
  (try Unix.mkdir build_dir 0o777 with
   | Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let* ocaml_config = Config.ocaml_config () in
  Config.set_child_runtime_defaults ocaml_config;
  let ext_obj = Config.ext_obj ocaml_config in
  let* libraries =
    let ccomp_type = Config.ccomp_type ocaml_config in
    let word_size = Config.word_size ocaml_config in
    let os_type = Config.os_type ocaml_config in
    let architecture = Config.architecture ocaml_config in
    let stdlib = Config.standard_library ocaml_config in
    let c_flags = Config.ocamlc_c_flags ocaml_config in
    assemble_libraries
      task
      ~ext_obj
      ~ccomp_type
      ~architecture
      ~word_size
      ~os_type
      ~stdlib
      ~c_flags
  in
  let c_files = List.concat_map ~f:(fun (lib : Library.t) -> lib.c_files) libraries in
  let asm_files = List.concat_map ~f:(fun (lib : Library.t) -> lib.asm_files) libraries in
  let* dependencies = get_dependencies libraries in
  let ocaml_system = Config.system ocaml_config in
  let build_flags = get_flags ocaml_system build_flags in
  let link_flags = get_flags ocaml_system link_flags in
  let c_compiler = Config.c_compiler ocaml_config in
  build
    ~ext_obj
    ~c_compiler
    ~dependencies
    ~asm_files
    ~c_files
    ~build_flags
    ~link_flags
    task
;;

let () = Fiber.run (main ())
