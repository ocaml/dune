open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker

let () = Dune_tests_common.init ()
let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 2_000
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

module Create_delete_case = struct
  type kind =
    | Create
    | Delete
    | Empty_git_create
    | Empty_git_delete
  [@@deriving sexp_of]

  type t =
    { kind : kind
    ; with_prefix : bool
    ; rel_path : string
    ; lines : string list
    }
  [@@deriving sexp_of]

  let quickcheck_generator =
    let* kind = Gen.of_list [ Create; Delete; Empty_git_create; Empty_git_delete ] in
    let* with_prefix = Gen.bool in
    let* rel_path = Gen.of_list [ "foo.ml"; "src/bar.ml"; "a/b/c.txt" ] in
    let* n = Gen.int_uniform_inclusive 1 6 in
    let+ lines =
      Gen.list_with_length
        ~length:n
        (Gen.of_list [ "alpha"; "beta"; "-- dashes"; "++ pluses"; "" ])
    in
    { kind; with_prefix; rel_path; lines }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { kind; with_prefix; rel_path; lines } ->
      Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) lines
      |> Sequence.filter ~f:(fun ls -> not (List.is_empty ls))
      |> Sequence.map ~f:(fun ls -> { kind; with_prefix; rel_path; lines = ls }))
  ;;
end

let%quick_test
    ("Dune_patch parse_patches handles create, delete, and empty Git_ext patches with \
      exact paths"
     [@config quick_test_config])
  =
  fun ({ kind; with_prefix; rel_path; lines } : Create_delete_case.t) ->
  let path side = if with_prefix then side ^ "/" ^ rel_path else rel_path in
  let n = List.length lines in
  let diff_text =
    match kind with
    | Create ->
      Printf.sprintf "--- /dev/null\n+++ %s\n@@ -0,0 +1,%d @@\n%s" (path "b") n
      @@ String.concat (List.map lines ~f:(fun l -> "+" ^ l ^ "\n"))
    | Delete ->
      Printf.sprintf "--- %s\n+++ /dev/null\n@@ -1,%d +0,0 @@\n%s" (path "a") n
      @@ String.concat (List.map lines ~f:(fun l -> "-" ^ l ^ "\n"))
    | Empty_git_create ->
      Printf.sprintf
        "diff --git a/%s b/%s\nnew file mode 100644\nindex 0000000..e69de29\n"
        rel_path
        rel_path
    | Empty_git_delete ->
      Printf.sprintf
        "diff --git a/%s b/%s\ndeleted file mode 100644\nindex e69de29..0000000\n"
        rel_path
        rel_path
  in
  let patches =
    Dune_patch.For_tests.parse_patches
      ~loc:Stdune.Loc.none
      ~patch_file:(Stdune.Path.of_string "test.patch")
      diff_text
  in
  let expected_path =
    if with_prefix
    then rel_path
    else (
      match String.lsplit2 rel_path ~on:'/' with
      | Some (_, rest) -> rest
      | None -> rel_path)
  in
  match kind, patches with
  | Create, [ patch ] ->
    (match patch.operation with
     | Patch.Create p -> assert (String.equal p expected_path)
     | _ -> assert false);
    let expected = String.concat (List.map lines ~f:(fun l -> l ^ "\n")) in
    let actual = Patch.patch ~cleanly:true None patch in
    assert (Option.equal String.equal actual (Some expected))
  | Delete, [ patch ] ->
    (match patch.operation with
     | Patch.Delete p -> assert (String.equal p expected_path)
     | _ -> assert false);
    let before = String.concat (List.map lines ~f:(fun l -> l ^ "\n")) in
    let actual = Patch.patch ~cleanly:true (Some before) patch in
    assert (Option.is_none actual)
  | Empty_git_create, [ patch ] ->
    (match patch.operation with
     | Patch.Git_ext (a, b, Patch.Create_only) ->
       assert (String.equal a rel_path);
       assert (String.equal b rel_path)
     | _ -> assert false)
  | Empty_git_delete, [ patch ] ->
    (match patch.operation with
     | Patch.Git_ext (a, b, Patch.Delete_only) ->
       assert (String.equal a rel_path);
       assert (String.equal b rel_path)
     | _ -> assert false)
  | _ -> assert false
;;

module Diff_roundtrip = struct
  type t =
    { filename : string
    ; before : string
    ; after : string
    ; with_git_header : bool
    ; crlf_header : bool
    }
  [@@deriving sexp_of]

  let gen_content =
    let gen_line =
      Gen.of_list
        [ "alpha"
        ; "beta"
        ; "gamma"
        ; "-- comment"
        ; "++ header"
        ; "-- /etc/passwd"
        ; "++ /etc/passwd"
        ; "@@ marker @@"
        ; "\\ No newline"
        ; ""
        ]
    in
    let* n = Gen.int_uniform_inclusive 1 8 in
    let* lines = Gen.list_with_length ~length:n gen_line in
    let+ trailing_nl = Gen.bool in
    let body = String.concat ~sep:"\n" lines in
    if String.is_empty body then "x\n" else if trailing_nl then body ^ "\n" else body
  ;;

  let quickcheck_generator =
    let* filename = Gen.of_list [ "foo.ml"; "a/foo.ml"; "a/b/c.ml" ] in
    let* before = gen_content in
    let* after = gen_content in
    let* with_git_header = Gen.bool in
    let+ crlf_header = Gen.bool in
    { filename; before; after; with_git_header; crlf_header }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { filename; before; after; with_git_header; crlf_header } ->
      let by_before =
        Shrink.shrink quickcheck_shrinker_string before
        |> Sequence.filter ~f:(fun s -> not (String.is_empty s))
        |> Sequence.map ~f:(fun s ->
          { filename; before = s; after; with_git_header; crlf_header })
      in
      let by_after =
        Shrink.shrink quickcheck_shrinker_string after
        |> Sequence.filter ~f:(fun s -> not (String.is_empty s))
        |> Sequence.map ~f:(fun s ->
          { filename; before; after = s; with_git_header; crlf_header })
      in
      Sequence.append by_before by_after)
  ;;
end

let%quick_test
    ("Patch.diff, Patch.pp, Dune_patch.parse_patches, and Patch.patch round-trip"
     [@config quick_test_config])
  =
  fun ({ filename; before; after; with_git_header; crlf_header } : Diff_roundtrip.t) ->
  match Patch.diff (Some ("a/" ^ filename, before)) (Some ("b/" ^ filename, after)) with
  | None -> assert (String.equal before after)
  | Some diff ->
    let body = Stdlib.Format.asprintf "%a" Patch.pp diff in
    let diff_text =
      if with_git_header
      then (
        let eol = if crlf_header then "\r\n" else "\n" in
        Printf.sprintf "diff --git a/%s b/%s%s%s" filename filename eol body)
      else body
    in
    let patches =
      Dune_patch.For_tests.parse_patches
        ~loc:Stdune.Loc.none
        ~patch_file:(Stdune.Path.of_string "test.patch")
        diff_text
    in
    (match patches with
     | [ patch ] ->
       (match patch.operation with
        | Patch.Edit (old_p, new_p) ->
          assert (String.equal old_p filename);
          assert (String.equal new_p filename)
        | _ -> assert false);
       let actual = Patch.patch ~cleanly:true (Some before) patch in
       assert (Option.equal String.equal actual (Some after))
     | _ -> assert false)
;;

module Bad_path_case = struct
  type t =
    { old_path : string
    ; new_path : string
    }
  [@@deriving sexp_of]

  let bad_paths =
    [ "../escape.ml"; "a/../../escape.ml"; "."; "./"; "/etc/passwd"; "/abs/file.ml" ]
  ;;

  let quickcheck_generator =
    let* bad = Gen.of_list bad_paths in
    let* other = Gen.of_list [ "a/foo.ml"; "/dev/null"; bad ] in
    let+ swap = Gen.bool in
    if swap
    then { old_path = other; new_path = bad }
    else { old_path = bad; new_path = other }
  ;;

  let quickcheck_shrinker = Shrink.atomic
end

let%quick_test
    ("Dune_patch.prefix_of_patch rejects absolute, root, and parent-escaping paths"
     [@config quick_test_config])
  =
  fun ({ old_path; new_path } : Bad_path_case.t) ->
  let diff_text =
    Printf.sprintf "--- %s\n+++ %s\n@@ -1,1 +1,1 @@\n-a\n+b\n" old_path new_path
  in
  match Dune_patch.For_tests.prefix_of_patch ~patch_loc:Stdune.Loc.none diff_text with
  | _ -> assert false
  | exception Stdune.User_error.E _ -> ()
;;
