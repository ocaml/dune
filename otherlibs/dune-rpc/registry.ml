open Import

(* CR-someday rgrinberg: use [Stdune.Filename.t] properly *)
module Filename = Stdlib.Filename

module File = struct
  type t =
    { path : string
    ; contents : string
    }
end

module Dune = struct
  module T = struct
    type t =
      { root : string
      ; pid : Pid.t
      ; where : Where.t
      }

    let repr =
      Repr.record
        "dune"
        [ Repr.field "root" Repr.string ~get:(fun { root; _ } -> root)
        ; Repr.field "pid" Pid.repr ~get:(fun { pid; _ } -> pid)
        ; Repr.field "where" Where.repr ~get:(fun { where; _ } -> where)
        ]
    ;;

    let to_dyn = Repr.to_dyn repr
  end

  module T_with_compare = struct
    include T
    include Repr.Poly (T)
  end

  include T_with_compare
  module C = Comparable.Make (T_with_compare)
  module Set = C.Set

  let create ~where ~root ~pid = { where; root; pid }
  let root t = t.root
  let where t = t.where
  let pid t = Pid.to_int t.pid
  let filename dune = Printf.sprintf "%d.csexp" (Pid.to_int dune.pid)

  let sexp : t Conv.value =
    let open Conv in
    record
      (Record.make (fun where root pid -> { where; root; pid })
       |> Record.field "where" (required Where.sexp) ~get:where
       |> Record.field "root" (required string) ~get:root
       |> Record.field "pid" (required Pid.conv) ~get:(fun { pid; _ } -> pid)
       |> Record.finish)
  ;;

  type error =
    | Of_sexp of Conv.error
    | Csexp of
        { position : int
        ; message : string
        }

  exception E of error

  let () =
    Printexc.register_printer (function
      | E (Of_sexp e) -> Some (Dyn.to_string (Conv.dyn_of_error e))
      | E (Csexp { position; message }) ->
        Some
          (Dyn.to_string
             (let open Dyn in
              record [ "message", string message; "position", int position ]))
      | _ -> None)
  ;;

  let of_file (f : File.t) =
    match Csexp.parse_string f.contents with
    | Error (position, message) -> Error (Csexp { position; message })
    | Ok s ->
      (match Conv.of_sexp sexp ~version:(0, 0) s with
       | Ok s -> Ok s
       | Error e -> Error (Of_sexp e))
  ;;
end

module Config = struct
  type t = Xdg.t

  let base_dir t =
    match Xdg.runtime_dir t with
    | Some runtime -> runtime
    | None -> Xdg.data_dir t
  ;;

  let watch_dir t = Filename.concat (base_dir t) "dune/rpc"
  let batch_dir t = Filename.concat (base_dir t) "dune/rpc-batch"
  let create x = x

  let register_in ~dir dune =
    let file =
      let contents = Conv.to_sexp Dune.sexp dune |> Csexp.to_string in
      let path = Filename.concat dir (Dune.filename dune) in
      { File.contents; path }
    in
    `Caller_should_write file
  ;;

  let register t dune = register_in ~dir:(watch_dir t) dune
  let register_batch t dune = register_in ~dir:(batch_dir t) dune
end

type nonrec t =
  { config : Config.t
  ; mutable last_mtime : float option
  ; mutable current : Dune.t list
  }

let create config = { config; last_mtime = None; current = [] }
let current t = t.current

module Refresh = struct
  type t =
    { added : Dune.t list
    ; removed : Dune.t list
    ; errored : (string * exn) list
    }

  let empty = { added = []; removed = []; errored = [] }
  let added t = t.added
  let removed t = t.removed
  let errored t = t.errored
end

module Poll
    (Fiber : sig
       type 'a t

       val return : 'a -> 'a t
       val parallel_map : 'a list -> f:('a -> 'b t) -> 'b list t

       module O : sig
         val ( let* ) : 'a t -> ('a -> 'b t) -> 'b t
         val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
       end
     end)
    (IO : sig
       val scandir : string -> (string list, exn) result Fiber.t
       val stat : string -> ([ `Mtime of float ], exn) result Fiber.t
       val read_file : string -> (string, exn) result Fiber.t
     end) =
struct
  open Fiber.O

  let ( let** ) x f =
    let* x = x in
    match x with
    | Ok s -> f s
    | Error e -> Fiber.return (Error e)
  ;;

  let ( let++ ) x f =
    let+ x = x in
    match x with
    | Ok s -> Ok (f s)
    | Error e -> Error e
  ;;

  let poll t =
    let dir = Config.watch_dir t.config in
    let** (`Mtime mtime) = IO.stat dir in
    let skip =
      match t.last_mtime with
      | Some last_mtime -> last_mtime = mtime
      | None -> false
    in
    t.last_mtime <- Some mtime;
    if skip
    then Fiber.return (Ok Refresh.empty)
    else
      let++ results =
        let** contents = IO.scandir dir in
        let contents =
          List.filter contents ~f:(fun fname ->
            fname <> "." && fname <> ".." && not (String.starts_with ~prefix:".#" fname))
        in
        let+ res =
          Fiber.parallel_map contents ~f:(fun fname ->
            let path = Filename.concat dir fname in
            let+ contents = IO.read_file path in
            ( path
            , match contents with
              | Error e -> Error e
              | Ok contents ->
                let file = { File.contents; path } in
                (match Dune.of_file file with
                 | Ok _ as s -> s
                 | Error e -> Error (Dune.E e)) ))
        in
        Ok res
      in
      let new_current, errored =
        List.partition_map results ~f:(fun (file, res) ->
          match res with
          | Ok s -> Left s
          | Error e -> Right (file, e))
      in
      let current = t.current in
      t.current <- new_current;
      let module Set = Dune.Set in
      let new_current = Set.of_list new_current in
      let current = Set.of_list current in
      { Refresh.added = Set.to_list (Set.diff new_current current)
      ; removed = Set.to_list (Set.diff current new_current)
      ; errored
      }
  ;;
end
