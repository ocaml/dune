module Grpc_frame = Dune_reapi.Grpc_frame
module Grpc_client = Dune_reapi.Grpc_client
module Digest = Dune_reapi.Digest
module Merkle = Dune_reapi.Merkle
module Reapi_client = Dune_reapi.Reapi_client
module Cli = Dune_reapi.Cli
module Re = Dune_reapi_proto.Remote_execution.Build.Bazel.Remote.Execution.V2

let with_temp_dir f =
  let base = Filename.temp_file "dune-reapi-test-" "" in
  Sys.remove base;
  Unix.mkdir base 0o755;
  let rec rm_rf path =
    match Unix.lstat path with
    | { Unix.st_kind = Unix.S_DIR; _ } ->
      Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path);
      Unix.rmdir path
    | _ -> Unix.unlink path
    | exception Unix.Unix_error _ -> ()
  in
  Fun.protect ~finally:(fun () -> rm_rf base) (fun () -> f base)
;;

let write_ok ~root ~rel_path ~executable contents =
  Result.get_ok (Merkle.write_file_under ~root ~rel_path ~executable contents)
;;

let%expect_test "grpc_frame encode/decode across chunk boundaries and fast path" =
  let f1 = Grpc_frame.encode "hello" in
  let f2 = Grpc_frame.encode "" in
  let f3 = Grpc_frame.encode "world!" in
  let combined = f1 ^ f2 ^ f3 in
  let dec = Grpc_frame.Decoder.create () in
  let collected = ref [] in
  for i = 0 to String.length combined - 1 do
    Grpc_frame.Decoder.feed dec (String.sub combined i 1);
    match Grpc_frame.Decoder.take_messages dec with
    | Ok msgs -> collected := !collected @ msgs
    | Error err -> Printf.printf "ERROR: %s\n" err
  done;
  Printf.printf "has_trailing=%b\n" (Grpc_frame.Decoder.has_trailing_bytes dec);
  List.iter (fun m -> Printf.printf "msg=%S\n" m) !collected;
  (* Zero-buffer fast path via feed_iter *)
  let dec2 = Grpc_frame.Decoder.create () in
  let fast = ref [] in
  let res =
    Grpc_frame.Decoder.feed_iter dec2 combined ~f:(fun m ->
      fast := m :: !fast;
      Ok ())
  in
  Printf.printf
    "fast_ok=%b same=%b trailing=%b\n"
    (Result.is_ok res)
    (List.rev !fast = !collected)
    (Grpc_frame.Decoder.has_trailing_bytes dec2);
  (* Compressed frame rejection and trailing byte detection *)
  let dec3 = Grpc_frame.Decoder.create () in
  let comp_res =
    Grpc_frame.Decoder.feed_iter dec3 "\x01\x00\x00\x00\x01x" ~f:(fun _ -> Ok ())
  in
  Printf.printf "compressed_rejected=%b\n" (Result.is_error comp_res);
  let dec4 = Grpc_frame.Decoder.create () in
  ignore (Grpc_frame.Decoder.feed_iter dec4 "\x00\x00\x00\x00\x05hi" ~f:(fun _ -> Ok ()));
  Printf.printf "partial_trailing=%b\n" (Grpc_frame.Decoder.has_trailing_bytes dec4);
  [%expect
    {|
    has_trailing=false
    msg="hello"
    msg=""
    msg="world!"
    fast_ok=true same=true trailing=false
    compressed_rejected=true
    partial_trailing=true
    |}]
;;

let%expect_test "grpc_frame status, trailer precedence, and percent encoding" =
  let encoded = Grpc_frame.percent_encode "not found: 100% missing\n" in
  Printf.printf "encoded=%s\n" encoded;
  Printf.printf "decoded=%S\n" (Grpc_frame.percent_decode encoded);
  let st =
    Grpc_frame.Status.of_headers
      [ "content-type", "application/grpc"
      ; "grpc-status", "0"
      ; "grpc-status", "5"
      ; "grpc-message", encoded
      ]
  in
  (match st with
   | None -> Printf.printf "none\n"
   | Some s ->
     Printf.printf
       "ok=%b str=%S\n"
       (Grpc_frame.Status.is_ok s)
       (Grpc_frame.Status.to_string s));
  [%expect
    {|
    encoded=not found: 100%25 missing%0A
    decoded="not found: 100% missing\n"
    ok=false str="NOT_FOUND: not found: 100% missing\n"
    |}]
;;

let%expect_test "grpc_client endpoint parsing" =
  let show s =
    match Grpc_client.parse_endpoint s with
    | Ok { scheme; host; port } ->
      let scheme =
        match scheme with
        | `Grpc -> "grpc"
        | `Grpcs -> "grpcs"
      in
      Printf.printf "%s -> %s://%s:%d\n" s scheme host port
    | Error msg -> Printf.printf "%s -> ERROR: %s\n" s msg
  in
  show "grpc://127.0.0.1:50051";
  show "grpcs://remote.buildbuddy.io";
  show "grpc://localhost";
  show "grpc://[::1]:50051";
  show "grpcs://[::1]";
  show "grpc://[::1";
  show "grpc://127.0.0.1:0";
  show "grpc://127.0.0.1:70000";
  show "ftp://example.com";
  show "127.0.0.1:50051";
  [%expect
    {|
    grpc://127.0.0.1:50051 -> grpc://127.0.0.1:50051
    grpcs://remote.buildbuddy.io -> grpcs://remote.buildbuddy.io:443
    grpc://localhost -> grpc://localhost:80
    grpc://[::1]:50051 -> grpc://::1:50051
    grpcs://[::1] -> grpcs://::1:443
    grpc://[::1 -> ERROR: unclosed IPv6 host in gRPC endpoint "grpc://[::1"
    grpc://127.0.0.1:0 -> ERROR: invalid port "0" in gRPC endpoint "grpc://127.0.0.1:0"
    grpc://127.0.0.1:70000 -> ERROR: invalid port "70000" in gRPC endpoint "grpc://127.0.0.1:70000"
    ftp://example.com -> ERROR: unsupported gRPC URI scheme "ftp"
    127.0.0.1:50051 -> ERROR: missing scheme in gRPC endpoint "127.0.0.1:50051" (use grpc:// or grpcs://)
    |}]
;;

let%expect_test "sha256 digest matches standard vectors" =
  Printf.printf "empty=%s\n" (Digest.to_string Digest.empty);
  Printf.printf "abc=%s\n" (Digest.to_string (Digest.of_string "abc"));
  with_temp_dir (fun dir ->
    write_ok ~root:dir ~rel_path:"sample.txt" ~executable:false "abc";
    let p = Filename.concat dir "sample.txt" in
    Printf.printf
      "file_matches=%b\n"
      (Digest.equal (Digest.of_file p) (Digest.of_string "abc")));
  [%expect
    {|
    empty=e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855/0
    abc=ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad/3
    file_matches=true
    |}]
;;

let%expect_test "merkle tree builds virtual inputs, caches digests, and breaks cycles" =
  let module Inline_file = Dune_rpc.Private.Remote_action.Inline_file in
  with_temp_dir (fun dir ->
    write_ok ~root:dir ~rel_path:"real_src.ml" ~executable:false "let x = 42\n";
    let external_file = Filename.concat dir "real_src.ml" in
    let root1 = Filename.concat dir "sb1" in
    let root2 = Filename.concat dir "sb2" in
    write_ok ~root:root1 ~rel_path:"default/bin/run.sh" ~executable:true "#!/bin/sh\n";
    Unix.symlink external_file (Filename.concat root1 "default/src.ml");
    Unix.symlink "nonexistent_target" (Filename.concat root1 "default/dangling");
    write_ok ~root:root2 ~rel_path:"bin/run.sh" ~executable:true "#!/bin/sh\n";
    write_ok ~root:root2 ~rel_path:"src.ml" ~executable:false "let x = 42\n";
    Unix.symlink "nonexistent_target" (Filename.concat root2 "dangling");
    let digest_cache = Merkle.Digest_cache.create () in
    let build
          ?(output_root = root1)
          ?(input_dirs = [])
          ?(input_files = [])
          ?(input_copies = [])
          ?(input_inlines = [])
          ()
      =
      Result.get_ok
        (Merkle.build_of_inputs
           ~digest_cache
           ~output_root
           ~input_dirs
           ~input_files
           ~input_copies
           ~input_inlines)
    in
    let inline =
      [ { Inline_file.path = "default/inline.txt"; content = "hi\n"; executable = false }
      ]
    in
    let t1 =
      build
        ~input_dirs:[ "default/empty" ]
        ~input_files:[ "default/bin/run.sh"; "default/src.ml"; "default/dangling" ]
        ~input_inlines:inline
        ()
    in
    let after_t1 = Merkle.Digest_cache.length digest_cache in
    let t2 =
      build
        ~input_dirs:[ "default/empty" ]
        ~input_copies:[ "default", root2 ]
        ~input_inlines:inline
        ()
    in
    let t1_again =
      build
        ~input_dirs:[ "default/empty" ]
        ~input_files:[ "default/bin/run.sh"; "default/src.ml"; "default/dangling" ]
        ~input_inlines:inline
        ()
    in
    (* Modify file content -> digest cache invalidates via new size/inode/mtime *)
    write_ok ~root:root2 ~rel_path:"src.ml" ~executable:false "let x = 9999\n";
    let t2_modified =
      build
        ~input_dirs:[ "default/empty" ]
        ~input_copies:[ "default", root2 ]
        ~input_inlines:inline
        ()
    in
    (* Ancestor symlink cycle inside a directory input does not recurse infinitely *)
    Unix.symlink root1 (Filename.concat root1 "default/loop");
    let t_cycle =
      build
        ~input_dirs:[ "default/empty" ]
        ~input_files:[ "default" ]
        ~input_inlines:inline
        ()
    in
    (* Inline overrides staged build file at the same path *)
    let t_override =
      build
        ~input_files:[ "default/src.ml" ]
        ~input_inlines:
          [ { path = "default/src.ml"; content = "new"; executable = false } ]
        ()
    in
    let t_direct =
      build
        ~input_inlines:
          [ { path = "default/src.ml"; content = "new"; executable = false } ]
        ()
    in
    Printf.printf "deterministic=%b\n" (Digest.equal t1.root_digest t2.root_digest);
    Printf.printf "cached_same=%b\n" (Digest.equal t1.root_digest t1_again.root_digest);
    Printf.printf
      "invalidated=%b\n"
      (not (Digest.equal t2.root_digest t2_modified.root_digest));
    Printf.printf "cycle_ok=%b\n" (not (Digest.equal t1.root_digest t_cycle.root_digest));
    Printf.printf
      "override_ok=%b\n"
      (Digest.equal t_override.root_digest t_direct.root_digest);
    Printf.printf
      "blob_count=%d cache_entries=%d\n"
      (List.length (Merkle.blobs t1))
      after_t1);
  [%expect
    {|
    deterministic=true
    cached_same=true
    invalidated=true
    cycle_ok=true
    override_ok=true
    blob_count=7 cache_entries=2
    |}]
;;

let%expect_test
    "merkle materialize_tree handles nested dirs, symlinks, and rejects cycles/traversal"
  =
  with_temp_dir (fun dir ->
    let blobs : string Digest.Tbl.t = Digest.Tbl.create 8 in
    let put s =
      let d = Digest.of_string s in
      Digest.Tbl.replace blobs d s;
      d
    in
    let d_hello = put "hello nested\n" in
    let d_script = put "#!/bin/sh\necho hi\n" in
    let sub_dir =
      Re.Directory.make
        ~files:[ Re.FileNode.make ~name:"hello.txt" ~digest:(Digest.to_proto d_hello) () ]
        ~symlinks:[ Re.SymlinkNode.make ~name:"link.txt" ~target:"hello.txt" () ]
        ()
    in
    let sub_digest =
      Digest.of_string (Merkle.encode_proto Re.Directory.to_proto sub_dir)
    in
    let root_dir =
      Re.Directory.make
        ~files:
          [ Re.FileNode.make
              ~name:"run.sh"
              ~digest:(Digest.to_proto d_script)
              ~is_executable:true
              ()
          ]
        ~directories:
          [ Re.DirectoryNode.make ~name:"sub" ~digest:(Digest.to_proto sub_digest) () ]
        ()
    in
    let tree = Re.Tree.make ~root:root_dir ~children:[ sub_dir ] () in
    let dest = Filename.concat dir "out" in
    let digest_cache = Merkle.Digest_cache.create () in
    let fetch_blobs ds =
      let res = Digest.Tbl.create (List.length ds) in
      List.iter
        (fun d ->
           Option.iter (fun s -> Digest.Tbl.replace res d s) (Digest.Tbl.find_opt blobs d))
        ds;
      Lwt.return_ok res
    in
    let r =
      Lwt_main.run
        (Merkle.materialize_tree ~digest_cache ~dest_dir:dest ~fetch_blobs tree)
    in
    Printf.printf
      "materialize_ok=%b cache_populated=%d\n"
      (Result.is_ok r)
      (Merkle.Digest_cache.length digest_cache);
    Printf.printf "link_target=%s\n" (Unix.readlink (Filename.concat dest "sub/link.txt"));
    Printf.printf
      "exec_bit=%b\n"
      ((Unix.lstat (Filename.concat dest "run.sh")).st_perm land 0o111 <> 0);
    (* Reject traversal entry name *)
    let bad_dir =
      Re.Directory.make
        ~files:[ Re.FileNode.make ~name:"../evil" ~digest:(Digest.to_proto d_hello) () ]
        ()
    in
    let bad_tree = Re.Tree.make ~root:bad_dir ~children:[] () in
    let r_bad =
      Lwt_main.run (Merkle.materialize_tree ~dest_dir:dest ~fetch_blobs bad_tree)
    in
    Printf.printf "bad_entry_rejected=%b\n" (Result.is_error r_bad);
    (* Reject cyclic Directory reference *)
    let cyc_d = Digest.of_string "cyclic-placeholder" in
    let cyc_dir =
      Re.Directory.make
        ~directories:
          [ Re.DirectoryNode.make ~name:"self" ~digest:(Digest.to_proto cyc_d) () ]
        ()
    in
    let cyc_bytes = Merkle.encode_proto Re.Directory.to_proto cyc_dir in
    let cyc_real_d = Digest.of_string cyc_bytes in
    let cyc_dir2 =
      Re.Directory.make
        ~directories:
          [ Re.DirectoryNode.make ~name:"a" ~digest:(Digest.to_proto cyc_real_d) () ]
        ()
    in
    let cyc_tbl : Re.Directory.t Digest.Tbl.t = Digest.Tbl.create 4 in
    Digest.Tbl.replace cyc_tbl cyc_real_d cyc_dir;
    Digest.Tbl.replace cyc_tbl cyc_d cyc_dir2;
    let cyc_tree = Re.Tree.make ~root:cyc_dir2 ~children:[] () in
    let r_cyc =
      Merkle.materialize_tree_sync ~dest_dir:dest ~dirs:cyc_tbl ~blobs cyc_tree
    in
    Printf.printf "cycle_rejected=%b\n" (Result.is_error r_cyc));
  [%expect
    {|
    materialize_ok=true cache_populated=2
    link_target=hello.txt
    exec_bit=true
    bad_entry_rejected=true
    cycle_rejected=true
    |}]
;;

let%expect_test "relative_path computes executable paths from working_dir" =
  let show from_dir target =
    Printf.printf
      "%s -> %s = %s\n"
      from_dir
      target
      (Reapi_client.relative_path ~from_dir ~target)
  in
  show "default" "default/bin/tool.exe";
  show "default/sub" "default/bin/tool.exe";
  show "default/a/b" "default/a/b/tool.exe";
  show "" "default/tool.exe";
  [%expect
    {|
    default -> default/bin/tool.exe = ./bin/tool.exe
    default/sub -> default/bin/tool.exe = ../bin/tool.exe
    default/a/b -> default/a/b/tool.exe = ./tool.exe
     -> default/tool.exe = ./default/tool.exe
    |}]
;;

let%expect_test "cli argv parsing" =
  let argv =
    [| "dune-reapi"
     ; "--endpoint=grpcs://remote.buildbuddy.io"
     ; "--instance-name"
     ; "my-inst"
     ; "-H"
     ; "x-buildbuddy-api-key=secret=123"
     ; "--platform"
     ; "OSFamily=linux"
     ; "--ca-cert"
     ; "/tmp/ca.pem"
     ; "--skip-cache-lookup"
     ; "--rpc-fd"
     ; "7"
     ; "--name"
     ; "remote-action-runner"
    |]
  in
  (match Cli.parse_argv argv with
   | Ok (`Run opts) ->
     Printf.printf
       "endpoint=%s inst=%s headers=%d platform=%d ca=%s skip=%b fd=%d\n"
       opts.endpoint
       opts.instance_name
       (List.length opts.headers)
       (List.length opts.platform)
       (Option.value ~default:"none" opts.ca_cert)
       opts.skip_cache_lookup
       (Option.get opts.rpc_fd);
     List.iter (fun (k, v) -> Printf.printf "header: %s=%s\n" k v) opts.headers
   | Ok `Help -> Printf.printf "help\n"
   | Error msg -> Printf.printf "error: %s\n" msg);
  [%expect
    {|
    endpoint=grpcs://remote.buildbuddy.io inst=my-inst headers=1 platform=1 ca=/tmp/ca.pem skip=true fd=7
    header: x-buildbuddy-api-key=secret=123
    |}]
;;

let%expect_test "merkle rejects path traversal and symlink escapes" =
  with_temp_dir (fun dir ->
    let root = Filename.concat dir "sandbox" in
    let outside = Filename.concat dir "outside" in
    Unix.mkdir root 0o755;
    Unix.mkdir outside 0o755;
    Unix.symlink outside (Filename.concat root "escape");
    let show label = function
      | Ok () -> Printf.printf "%s: ok\n" label
      | Error _ -> Printf.printf "%s: rejected\n" label
    in
    show
      "dotdot"
      (Merkle.write_file_under ~root ~rel_path:"../pwn.txt" ~executable:false "x");
    show
      "abs"
      (Merkle.write_file_under ~root ~rel_path:"/tmp/pwn.txt" ~executable:false "x");
    show
      "symlink_dir"
      (Merkle.write_file_under ~root ~rel_path:"escape/pwn.txt" ~executable:false "x");
    show
      "valid"
      (Merkle.write_file_under ~root ~rel_path:"sub/ok.txt" ~executable:false "hello");
    Printf.printf "outside_empty=%b\n" (Array.length (Sys.readdir outside) = 0));
  [%expect
    {|
    dotdot: rejected
    abs: rejected
    symlink_dir: rejected
    valid: ok
    outside_empty=true
    |}]
;;

let%expect_test "merkle per-build path cache hits without stat and clears cleanly" =
  with_temp_dir (fun dir ->
    let root = Filename.concat dir "build" in
    Unix.mkdir root 0o755;
    let digest_cache = Merkle.Digest_cache.create () in
    let try_cached files =
      Merkle.try_build_of_inputs_cached
        ~digest_cache
        ~output_root:root
        ~input_dirs:[]
        ~input_files:files
        ~input_copies:[]
        ~input_inlines:[]
    in
    let build files =
      Result.get_ok
        (Merkle.build_of_inputs
           ~digest_cache
           ~output_root:root
           ~input_dirs:[]
           ~input_files:files
           ~input_copies:[]
           ~input_inlines:[])
    in
    let content = "hello cached output\n" in
    Result.get_ok
      (Merkle.write_file_under
         ~digest_cache
         ~digest:(Digest.of_string content)
         ~root
         ~rel_path:"default/a.txt"
         ~executable:false
         content);
    let hit_after_write =
      match try_cached [ "default/a.txt" ] with
      | Some (Ok tree) -> Some tree.root_digest
      | _ -> None
    in
    let slow_tree = build [ "default/a.txt" ] in
    Printf.printf
      "hit_after_write=%b matches_slow=%b\n"
      (Option.is_some hit_after_write)
      (Option.equal Digest.equal hit_after_write (Some slow_tree.root_digest));
    (* Overwrite on disk: per-build path cache still serves the cached digest
       without re-statting until clear_paths is called. *)
    Result.get_ok
      (Merkle.write_file_under
         ~root
         ~rel_path:"default/a.txt"
         ~executable:false
         "modified content\n");
    let hit_before_clear =
      match try_cached [ "default/a.txt" ] with
      | Some (Ok tree) -> Digest.equal tree.root_digest slow_tree.root_digest
      | _ -> false
    in
    Merkle.Digest_cache.clear_paths digest_cache;
    let miss_after_clear = Option.is_none (try_cached [ "default/a.txt" ]) in
    let rebuilt = build [ "default/a.txt" ] in
    let changed_after_clear =
      not (Digest.equal rebuilt.root_digest slow_tree.root_digest)
    in
    let hit_after_rebuild =
      match try_cached [ "default/a.txt" ] with
      | Some (Ok tree) -> Digest.equal tree.root_digest rebuilt.root_digest
      | _ -> false
    in
    Printf.printf
      "hit_before_clear=%b miss_after_clear=%b changed_after_clear=%b hit_after_rebuild=%b\n"
      hit_before_clear
      miss_after_clear
      changed_after_clear
      hit_after_rebuild);
  [%expect
    {|
    hit_after_write=true matches_slow=true
    hit_before_clear=true miss_after_clear=true changed_after_clear=true hit_after_rebuild=true
    |}]
;;
