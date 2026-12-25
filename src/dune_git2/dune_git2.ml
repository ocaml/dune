external init : unit -> unit = "dune_git2_init"

let () = init ()

module Oid = struct
  type t = string

  let equal = String.equal
  let compare = String.compare
  let hash = Hashtbl.hash

  let hex_digit c =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
    | _ -> -1
  ;;

  let of_hex s =
    if String.length s <> 40
    then None
    else (
      let b = Bytes.create 20 in
      let rec loop i =
        if i = 20
        then Some (Bytes.unsafe_to_string b)
        else (
          let hi = hex_digit (String.unsafe_get s (2 * i)) in
          let lo = hex_digit (String.unsafe_get s ((2 * i) + 1)) in
          if hi < 0 || lo < 0
          then None
          else (
            Bytes.unsafe_set b i (Char.unsafe_chr ((hi lsl 4) lor lo));
            loop (i + 1)))
      in
      loop 0)
  ;;

  let hex_chars = "0123456789abcdef"

  let to_hex t =
    let b = Bytes.create 40 in
    for i = 0 to 19 do
      let v = Char.code (String.unsafe_get t i) in
      Bytes.unsafe_set b (2 * i) (String.unsafe_get hex_chars (v lsr 4));
      Bytes.unsafe_set b ((2 * i) + 1) (String.unsafe_get hex_chars (v land 0x0f))
    done;
    Bytes.unsafe_to_string b
  ;;
end

type entry_kind =
  | Blob of Oid.t
  | Tree
  | Commit of Oid.t

module Repo = struct
  type t

  external open_ : string -> (t, string) result = "dune_git2_repo_open"
  external init_bare : string -> (t, string) result = "dune_git2_repo_init_bare"
  external odb_refresh : t -> unit = "dune_git2_odb_refresh"
  external odb_exists : t -> Oid.t -> bool = "dune_git2_odb_exists"
  external revparse_commit : t -> string -> Oid.t option = "dune_git2_revparse_commit"

  external reference_create_force
    :  t
    -> name:string
    -> target:Oid.t
    -> (unit, string) result
    = "dune_git2_reference_create_force"

  external commit_tree_id
    :  t
    -> Oid.t
    -> (Oid.t, string) result
    = "dune_git2_commit_tree_id"

  external read_blobs
    :  t
    -> Oid.t array
    -> (string array, int) result
    = "dune_git2_read_blobs"

  external tree_read_blob_bypath
    :  t
    -> tree:Oid.t
    -> path:string
    -> string option
    = "dune_git2_tree_read_blob_bypath"

  external tree_entry_kind
    :  t
    -> tree:Oid.t
    -> path:string
    -> entry_kind option
    = "dune_git2_tree_entry_kind"

  external tree_list_immediate
    :  t
    -> tree:Oid.t
    -> path:string
    -> (string * entry_kind) list
    = "dune_git2_tree_list_immediate"

  external tree_list_blobs_recursive
    :  t
    -> tree:Oid.t
    -> path:string
    -> ((string * Oid.t) list * string list, string) result
    = "dune_git2_tree_list_blobs_recursive"

  external opam_package_versions
    :  t
    -> tree:Oid.t
    -> pkg_name:string
    -> ((string * Oid.t) list, string) result
    = "dune_git2_opam_package_versions"
end

external parse_config_blob
  :  string
  -> ((string * string * string) list, string) result
  = "dune_git2_parse_config_blob"

external checkout_trees
  :  repo_path:string
  -> (string * Oid.t) array
  -> (unit, string) result
  = "dune_git2_checkout_trees"
