module Re = Dune_reapi_proto.Remote_execution.Build.Bazel.Remote.Execution.V2

type t =
  { hash : string
  ; size_bytes : int
  }

let equal a b = String.equal a.hash b.hash && Int.equal a.size_bytes b.size_bytes
let hash_digest { hash; size_bytes } = Hashtbl.hash hash lxor size_bytes

module Tbl = Hashtbl.Make (struct
    type nonrec t = t

    let equal = equal
    let hash = hash_digest
  end)

let to_string { hash; size_bytes } = Printf.sprintf "%s/%d" hash size_bytes

let of_string s =
  let hash = Digestif.SHA256.(digest_string s |> to_hex) in
  { hash; size_bytes = String.length s }
;;

let empty = of_string ""

(* Pool reusable 64 KiB read buffers so hashing files does not churn OCaml's
   major heap (64 KiB exceeds the minor-heap allocation threshold). *)
let buf_pool_mutex = Mutex.create ()
let buf_pool : bytes list ref = ref []
let max_pooled_bufs = 16

let acquire_buf () =
  match
    Stdune.Mutex.protect buf_pool_mutex (fun () ->
      match !buf_pool with
      | b :: rest ->
        buf_pool := rest;
        Some b
      | [] -> None)
  with
  | Some b -> b
  | None -> Bytes.create 65536
;;

let release_buf b =
  Stdune.Mutex.protect buf_pool_mutex (fun () ->
    if List.length !buf_pool < max_pooled_bufs then buf_pool := b :: !buf_pool)
;;

let of_file path =
  let fd = Unix.openfile path [ Unix.O_RDONLY; Unix.O_CLOEXEC ] 0 in
  let buf = acquire_buf () in
  Fun.protect
    ~finally:(fun () ->
      release_buf buf;
      try Unix.close fd with
      | Unix.Unix_error _ -> ())
    (fun () ->
       let len = Bytes.length buf in
       let rec loop ctx total =
         match Unix.read fd buf 0 len with
         | 0 -> { hash = Digestif.SHA256.(get ctx |> to_hex); size_bytes = total }
         | n ->
           let ctx = Digestif.SHA256.feed_bytes ctx ~off:0 ~len:n buf in
           loop ctx (total + n)
         | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ctx total
       in
       loop Digestif.SHA256.empty 0)
;;

let to_proto { hash; size_bytes } = Re.Digest.make ~hash ~size_bytes ()
let of_proto ({ Re.Digest.hash; size_bytes } : Re.Digest.t) = { hash; size_bytes }
