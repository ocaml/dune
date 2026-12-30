open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module AS = Dune_rules.Artifact_substitution
module SPath = Stdune.Path
module Section = Dune_section
module Package_name = Dune_lang.Package_name

let () = Dune_tests_common.init ()
let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 3_000
  ; sizes = Sequence.cycle_list_exn (List.init 20 ~f:Fn.id)
  }
;;

let gen_payload_char =
  Gen.weighted_union
    [ 4.0, Gen.of_list [ 'a'; 'b'; ':'; '%'; '/'; '.'; '-'; '_'; '0'; '9' ]
    ; 3.0, Gen.char_print
    ; 2.0, Gen.char_uniform_inclusive '\000' '\255'
    ]
;;

let gen_payload_string =
  let* len =
    Gen.weighted_union
      [ 5.0, Gen.int_uniform_inclusive 0 20; 2.0, Gen.int_uniform_inclusive 21 120 ]
  in
  Gen.list_with_length ~length:len gen_payload_char |> Gen.map ~f:String.of_char_list
;;

let gen_source_path =
  let gen_comp = Gen.of_list [ "a"; "b"; "src"; "foo_bar"; "x.ml"; ".hidden"; "dir-1" ] in
  let* n = Gen.int_uniform_inclusive 0 6 in
  let+ comps = Gen.list_with_length ~length:n gen_comp in
  match comps with
  | [] -> SPath.Source.root
  | _ -> SPath.Source.of_string (String.concat ~sep:"/" comps)
;;

let gen_package_name =
  let+ s = Gen.of_list [ "a"; "foo"; "bar-baz"; "my_pkg"; "p1"; "x+y" ] in
  Package_name.of_string s
;;

let gen_section =
  Gen.of_list
    [ Section.Lib
    ; Lib_root
    ; Libexec
    ; Libexec_root
    ; Bin
    ; Sbin
    ; Toplevel
    ; Share
    ; Share_root
    ; Etc
    ; Doc
    ; Stublibs
    ; Man
    ]
;;

let gen_min_len =
  Gen.weighted_union
    [ 4.0, Gen.return 0
    ; 3.0, Gen.of_list [ 9; 10; 50; 99; 100; 101; 999; 1000; 1001; 4096 ]
    ; 3.0, Gen.int_uniform_inclusive 0 250
    ]
;;

module Valid_subst = struct
  type t =
    { subst : AS.t
    ; min_len : int
    }

  let sexp_of_t { subst; min_len } =
    Sexp.List [ Sexp.Atom (Dyn.to_string (AS.to_dyn subst)); Int.sexp_of_t min_len ]
  ;;

  let quickcheck_generator =
    let* subst =
      Gen.weighted_union
        [ 3.0, Gen.map gen_source_path ~f:(fun p -> AS.Vcs_describe p)
        ; ( 3.0
          , let* kind = gen_section in
            let+ name = gen_package_name in
            AS.Location (kind, name) )
        ; 2.0, Gen.return (AS.Configpath Sourceroot)
        ; 2.0, Gen.return (AS.Configpath Stdlib)
        ; 2.0, Gen.return AS.Hardcoded_ocaml_path
        ; ( 4.0
          , let* n = Gen.int_uniform_inclusive 0 100 in
            let+ s = gen_payload_string in
            AS.Repeat (n, s) )
        ]
    in
    let+ min_len = gen_min_len in
    { subst; min_len }
  ;;

  let shrink_subst = function
    | AS.Repeat (n, s) ->
      let shrink_n =
        Shrink.shrink quickcheck_shrinker_int n
        |> Sequence.filter ~f:(fun k -> k >= 0)
        |> Sequence.map ~f:(fun k -> AS.Repeat (k, s))
      in
      let shrink_s =
        Shrink.shrink quickcheck_shrinker_string s
        |> Sequence.map ~f:(fun s' -> AS.Repeat (n, s'))
      in
      Sequence.append shrink_n shrink_s
    | AS.Vcs_describe p ->
      (match SPath.Source.parent p with
       | Some parent -> Sequence.singleton (AS.Vcs_describe parent)
       | None -> Sequence.empty)
    | _ -> Sequence.empty
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { subst; min_len } ->
      let by_subst =
        shrink_subst subst |> Sequence.map ~f:(fun s -> { subst = s; min_len })
      in
      let by_len =
        Shrink.shrink quickcheck_shrinker_int min_len
        |> Sequence.filter ~f:(fun l -> l >= 0)
        |> Sequence.map ~f:(fun l -> { subst; min_len = l })
      in
      Sequence.append by_subst by_len)
  ;;
end

let%quick_test
    ("Artifact_substitution.encode and decode round trip" [@config quick_test_config])
  =
  fun ({ subst; min_len } : Valid_subst.t) ->
  let encoded = AS.encode ~min_len subst in
  assert (String.length encoded >= min_len);
  assert (String.is_prefix encoded ~prefix:"%%DUNE_PLACEHOLDER:");
  assert (String.is_suffix encoded ~suffix:"%%");
  match AS.decode encoded with
  | None -> assert false
  | Some decoded -> assert (Dyn.equal (AS.to_dyn decoded) (AS.to_dyn subst))
;;

module Malformed_placeholder = struct
  type t = string [@@deriving sexp_of]

  let make_with_len body =
    let prefix = "%%DUNE_PLACEHOLDER:" in
    let suffix = ":" ^ body ^ "%%" in
    let len0 = String.length prefix + String.length suffix in
    let len =
      if len0 + 1 < 10
      then len0 + 1
      else if len0 + 2 < 100
      then len0 + 2
      else if len0 + 3 < 1000
      then len0 + 3
      else if len0 + 4 < 10000
      then len0 + 4
      else len0 + 5
    in
    Printf.sprintf "%s%d%s" prefix len suffix
  ;;

  let gen_token =
    Gen.weighted_union
      [ ( 4.0
        , Gen.of_list
            [ "repeat"
            ; "location"
            ; "vcs-describe"
            ; "configpath"
            ; "sourceroot"
            ; "stdlib"
            ; "hardcoded_ocaml_path"
            ; "lib"
            ; "bogus"
            ; "-1"
            ; "0"
            ; "1"
            ; "999"
            ; "65536"
            ; "999999999999999999999"
            ; "../foo"
            ; "/abs"
            ; ""
            ; "%"
            ; "%%"
            ] )
      ; 3.0, gen_payload_string
      ]
  ;;

  let quickcheck_generator =
    Gen.weighted_union
      [ ( 5.0
        , let* n = Gen.int_uniform_inclusive 0 6 in
          let+ parts = Gen.list_with_length ~length:n gen_token in
          make_with_len (String.concat ~sep:":" parts) )
      ; ( 3.0
        , let* { subst; min_len } = Valid_subst.quickcheck_generator in
          let s = AS.encode ~min_len subst in
          let len = String.length s in
          let* idx = Gen.int_uniform_inclusive 0 (len - 1) in
          let+ ch = gen_payload_char in
          let b = Stdlib.Bytes.of_string s in
          Stdlib.Bytes.set b idx ch;
          Stdlib.Bytes.unsafe_to_string b )
      ; 2.0, gen_payload_string
      ]
  ;;

  let quickcheck_shrinker = quickcheck_shrinker_string
end

let%quick_test
    ("Artifact_substitution.decode never raises on malformed placeholders"
     [@config quick_test_config])
  =
  fun (raw : Malformed_placeholder.t) ->
  match AS.decode raw with
  | None -> ()
  | Some (Repeat (n, _)) -> assert (n >= 0)
  | Some _ -> ()
;;

module Stream_case = struct
  type seg =
    | Plain of string
    | Placeholder of int * string * int
  [@@deriving sexp_of]

  type t =
    { segs : seg list
    ; chunk_sizes : int list
    }
  [@@deriving sexp_of]

  let gen_plain =
    let gen_piece =
      Gen.of_list
        [ "hello"
        ; "%"
        ; "%%"
        ; "%%DUNE_PLACEHOLDER:"
        ; "%%DUNE_PLACEHOLDER:999:bogus%%"
        ; "\000"
        ; "\n"
        ; "x"
        ]
    in
    let* n = Gen.int_uniform_inclusive 0 6 in
    Gen.list_with_length ~length:n gen_piece |> Gen.map ~f:(String.concat ~sep:"")
  ;;

  let gen_seg =
    Gen.weighted_union
      [ 3.0, Gen.map gen_plain ~f:(fun s -> Plain s)
      ; ( 3.0
        , let* count = Gen.int_uniform_inclusive 0 5 in
          let* unit_s = Gen.of_list [ ""; "a"; "xy"; "hello" ] in
          let+ min_len = Gen.of_list [ 0; 64; 128 ] in
          Placeholder (count, unit_s, min_len) )
      ]
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 5 in
    let* segs = Gen.list_with_length ~length:n gen_seg in
    let* k = Gen.int_uniform_inclusive 1 8 in
    let+ chunk_sizes =
      Gen.list_with_length
        ~length:k
        (Gen.weighted_union
           [ 3.0, Gen.of_list [ 1; 2; 3; 7; 16; 64 ]
           ; 2.0, Gen.int_uniform_inclusive 1 128
           ])
    in
    { segs; chunk_sizes }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { segs; chunk_sizes } ->
      let by_segs =
        Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) segs
        |> Sequence.map ~f:(fun s -> { segs = s; chunk_sizes })
      in
      let by_chunks =
        match chunk_sizes with
        | [ 1 ] -> Sequence.empty
        | _ -> Sequence.singleton { segs; chunk_sizes = [ 1 ] }
      in
      Sequence.append by_segs by_chunks)
  ;;
end

let scheduler_config =
  { Dune_scheduler.Scheduler.Config.concurrency = 1
  ; print_ctrl_c_warning = false
  ; watch_exclusions = []
  }
;;

let stream_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 150
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

let run_copy ~chunk_sizes data =
  let len = String.length data in
  let pos = ref 0 in
  let chunks = ref chunk_sizes in
  let next_chunk_size () =
    match !chunks with
    | [] ->
      chunks := chunk_sizes;
      List.hd_exn chunk_sizes
    | c :: rest ->
      chunks := rest;
      c
  in
  let input buf off max_len =
    let rem = len - !pos in
    if rem <= 0
    then 0
    else (
      let n = Int.min rem (Int.min max_len (next_chunk_size ())) in
      Stdlib.Bytes.blit_string data !pos buf off n;
      pos := !pos + n;
      n)
  in
  let out = Buffer.create len in
  let output buf off n = Buffer.add_subbytes out buf ~pos:off ~len:n in
  let status = ref AS.No_substitution in
  Dune_scheduler.Scheduler.Run.go scheduler_config ~file_watcher:No_watcher (fun () ->
    let open Fiber.O in
    let+ s =
      AS.copy ~conf:AS.Conf.dummy ~input_file:(SPath.of_string "test") ~input ~output
    in
    status := s);
  !status, Buffer.contents out
;;

let%quick_test
    ("Artifact_substitution.copy is chunk-boundary independent"
     [@config stream_test_config])
  =
  fun ({ segs; chunk_sizes } : Stream_case.t) ->
  let raw_parts, exp_parts, has_subst =
    List.fold segs ~init:([], [], false) ~f:(fun (rs, es, has) -> function
      | Stream_case.Plain s -> s :: rs, s :: es, has
      | Placeholder (count, unit_s, min_len) ->
        let encoded = AS.encode ~min_len (AS.Repeat (count, unit_s)) in
        let repl = String.concat (List.init count ~f:(fun _ -> unit_s)) in
        let replaced = AS.encode_replacement ~len:(String.length encoded) ~repl in
        encoded :: rs, replaced :: es, true)
  in
  let data = String.concat (List.rev raw_parts) in
  let expected = String.concat (List.rev exp_parts) in
  let status, actual = run_copy ~chunk_sizes data in
  assert (String.equal actual expected);
  assert (Int.equal (String.length actual) (String.length data));
  (match status, has_subst with
   | AS.Some_substitution, true | AS.No_substitution, false -> ()
   | _ -> assert false);
  (* Compare against single-shot read *)
  let status_all, actual_all =
    run_copy ~chunk_sizes:[ Int.max 1 (String.length data) ] data
  in
  assert (String.equal actual actual_all);
  assert (Poly.equal status status_all)
;;
