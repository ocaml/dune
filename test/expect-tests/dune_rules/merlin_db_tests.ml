open Stdune
module Context_name = Dune_engine.Context_name
module Compilation_mode = Dune_lang.Compilation_mode
module Implicit_transitive_deps = Dune_lang.Dune_project.Implicit_transitive_deps
module Module_name = Dune_lang.Module_name
module Module_reference = Dune_lang.Module_reference
module Ml_kind = Ocaml.Ml_kind
module Merlin = Dune_rules.Merlin
module Merlin_db = Dune_rules.Merlin_db

let () = Dune_tests_common.init ()

let with_temp_root f =
  let dir = Temp.create Dir ~prefix:"merlin-db-test-" ~suffix:"" in
  let db_dir = Path.relative dir "merlin-db" in
  let src_root = Path.relative dir "src" in
  Path.mkdir_p src_root;
  f ~db_dir ~src_root
;;

let sample_stanza
      ~for_
      ~obj_dir
      ~more_src_dirs
      ~direct_requires
      ~implicit_transitive_deps
      ~flags
      ~modules
      ~pp_config
      ~pp_deps
  =
  { Merlin_db.Stanza_entry.for_
  ; project_root = Path.Source.root
  ; obj_dir
  ; more_src_dirs
  ; direct_requires
  ; implicit_transitive_deps
  ; flags
  ; parameters = []
  ; pp_config
  ; pp_deps
  ; modules
  }
;;

let%expect_test "open_ro on missing database returns Ok None" =
  with_temp_root (fun ~db_dir ~src_root:_ ->
    (match Merlin_db.open_ro ~dir:db_dir with
     | Ok None -> print_endline "Ok None"
     | Ok (Some ro) ->
       Merlin_db.close_ro ro;
       print_endline "unexpected Some"
     | Error msg -> Printf.printf "Error: %s\n" msg);
    Printf.printf "dir exists: %b\n" (Fpath.exists (Path.to_string db_dir)));
  [%expect
    {|
    Ok None
    dir exists: false
    |}]
;;

let%expect_test "write, read, overwrite, and non-redundancy invariants" =
  with_temp_root (fun ~db_dir ~src_root:_ ->
    let ctx = Context_name.default in
    let rw = Merlin_db.open_rw ~dir:db_dir in
    let stdlib_dir = Path.external_ (Path.External.of_string "/fake/stdlib") in
    let mel_stdlib = Path.external_ (Path.External.of_string "/fake/melange") in
    let idx_ocaml =
      Path.build (Path.Build.of_string "default/.a.objs/cctx.ocaml-index")
    in
    let idx_mel =
      Path.build (Path.Build.of_string "default/.a.objs/melange/cctx.ocaml-index")
    in
    let dialects =
      { Merlin_db.Dialect_info.extensions =
          [ { Ml_kind.Dict.impl = Some ".re"; intf = Some ".rei" } ]
      ; readers = String.Map.singleton ".re" Nonempty_list.[ "refmt" ]
      }
    in
    Merlin_db.write_project
      rw
      ~ctx
      ~mode:Ocaml
      ~project_root:Path.Source.root
      ~context_info:
        { Merlin_db.Context_info.ocaml_stdlib_dir = Some stdlib_dir
        ; melange_stdlib_dir = None
        ; use_hidden_includes = true
        }
      ~indexes:[ idx_ocaml ]
      ~dialects;
    Merlin_db.write_project
      rw
      ~ctx
      ~mode:Melange
      ~project_root:Path.Source.root
      ~context_info:
        { Merlin_db.Context_info.ocaml_stdlib_dir = None
        ; melange_stdlib_dir = None
        ; use_hidden_includes = true
        }
      ~indexes:[ idx_mel ]
      ~dialects;
    let shared_lib =
      { Merlin_db.Lib_entry.public_obj_dir =
          Path.build (Path.Build.of_string "default/shared/.shared.objs/public_cmi")
      ; cmt_dir =
          Some (Path.build (Path.Build.of_string "default/shared/.shared.objs/byte"))
      ; src_dirs = [ Path.source (Path.Source.of_string "shared") ]
      ; requires = [ "L:hid\000hid" ]
      }
    in
    let hidden_lib =
      { Merlin_db.Lib_entry.public_obj_dir =
          Path.build (Path.Build.of_string "default/hid/.hid.objs/byte")
      ; cmt_dir = None
      ; src_dirs = [ Path.source (Path.Source.of_string "hid") ]
      ; requires = []
      }
    in
    let mod_foo =
      { Merlin_db.Module_entry.opens = [ Module_name.of_checked_string "Mylib" ]
      ; module_path = Nonempty_list.[ Module_name.of_checked_string "Foo" ]
      ; unit_name = "mylib__Foo"
      ; sources =
          [ { Merlin_db.Source.path = Path.Build.of_string "default/lib/foo.ml"
            ; kind = Ml_kind.Impl
            }
          ]
      }
    in
    let pp_flag =
      { Merlin_db.flag = Merlin_db.Pp_kind.Ppx; args = "/fake/ppx.exe --as-ppx" }
    in
    let pp_config =
      Module_reference.Per_item.of_mapping
        ~default:None
        [ [ (Path, Nonempty_list.[ Module_name.of_checked_string "Foo" ]) ], Some pp_flag
        ]
    in
    let stanza_entry =
      sample_stanza
        ~for_:Ocaml
        ~obj_dir:(Path.build (Path.Build.of_string "default/lib/.mylib.objs/byte"))
        ~more_src_dirs:[ Path.Source.of_string "lib" ]
        ~direct_requires:[ "L:shared\000shared" ]
        ~implicit_transitive_deps:Implicit_transitive_deps.Disabled_with_hidden_includes
        ~flags:[ "-w"; "-40" ]
        ~modules:[ mod_foo ]
        ~pp_config
        ~pp_deps:
          (Some
             (Path.Set.singleton
                (Path.external_ (Path.External.of_string "/fake/ppx.exe"))))
    in
    let mel_entry =
      sample_stanza
        ~for_:Melange
        ~obj_dir:(Path.build (Path.Build.of_string "default/lib/.mylib.objs/melange"))
        ~more_src_dirs:[ Path.Source.of_string "lib" ]
        ~direct_requires:[]
        ~implicit_transitive_deps:Implicit_transitive_deps.Enabled
        ~flags:[ "-mel" ]
        ~modules:[ mod_foo ]
        ~pp_config:(Module_reference.Per_item.for_all None)
        ~pp_deps:None
    in
    let libs =
      [ Compilation_mode.Ocaml, "L:shared\000shared", shared_lib
      ; Compilation_mode.Ocaml, "L:hid\000hid", hidden_lib
      ]
    in
    Merlin_db.write_stanza
      rw
      ~ctx
      ~dir:(Path.Source.of_string "lib")
      ~ident:"lib-mylib"
      ~melange_stdlib_dir:(Some mel_stdlib)
      ~libs
      ~stanza:Nonempty_list.[ stanza_entry; mel_entry ];
    (* Write a second stanza sharing the same dependency library *)
    let exe_entry =
      sample_stanza
        ~for_:Ocaml
        ~obj_dir:(Path.build (Path.Build.of_string "default/bin/.main.eobjs/byte"))
        ~more_src_dirs:[ Path.Source.of_string "bin" ]
        ~direct_requires:[ "L:shared\000shared" ]
        ~implicit_transitive_deps:Implicit_transitive_deps.Enabled
        ~flags:[]
        ~modules:
          [ { Merlin_db.Module_entry.opens = []
            ; module_path = Nonempty_list.[ Module_name.of_checked_string "Main" ]
            ; unit_name = "dune__exe__Main"
            ; sources =
                [ { Merlin_db.Source.path = Path.Build.of_string "default/bin/main.ml"
                  ; kind = Ml_kind.Impl
                  }
                ]
            }
          ]
        ~pp_config:(Module_reference.Per_item.for_all None)
        ~pp_deps:(Some Path.Set.empty)
    in
    Merlin_db.write_stanza
      rw
      ~ctx
      ~dir:(Path.Source.of_string "bin")
      ~ident:"exe-main"
      ~melange_stdlib_dir:None
      ~libs:[ Compilation_mode.Ocaml, "L:shared\000shared", shared_lib ]
      ~stanza:Nonempty_list.[ exe_entry ];
    (* Overwrite lib-mylib with updated flags to verify in-place replacement *)
    let updated_stanza_entry = { stanza_entry with flags = [ "-w"; "+a" ] } in
    Merlin_db.write_stanza
      rw
      ~ctx
      ~dir:(Path.Source.of_string "lib")
      ~ident:"lib-mylib"
      ~melange_stdlib_dir:(Some mel_stdlib)
      ~libs
      ~stanza:Nonempty_list.[ updated_stanza_entry; mel_entry ];
    let ro =
      match Merlin_db.open_ro ~dir:db_dir with
      | Ok (Some ro) -> ro
      | Ok None -> failwith "expected db"
      | Error msg -> failwith msg
    in
    (* Check stats: 1 context, 2 indexes (ocaml+melange), 2 dialects, 2 libs, 2 stanzas *)
    print_endline (Dyn.to_string (Merlin_db.Stats.to_dyn (Merlin_db.stats ro)));
    (* Verify context merge preserved both ocaml_stdlib_dir and melange_stdlib_dir *)
    let resolved =
      match
        Merlin_db.read_stanza
          ro
          ~ctx
          ~dir:(Path.Source.of_string "lib")
          ~ident:"lib-mylib"
      with
      | Ok (Some r) -> r
      | Ok None -> failwith "missing stanza"
      | Error msg -> failwith msg
    in
    let first, second =
      match resolved with
      | first :: second :: _ -> first, second
      | _ -> failwith "expected 2 resolved entries"
    in
    Printf.printf
      "ocaml stdlib: %s\n"
      (Option.map first.context.ocaml_stdlib_dir ~f:Path.to_string
       |> Option.value ~default:"none");
    Printf.printf
      "melange stdlib: %s\n"
      (Option.map second.context.melange_stdlib_dir ~f:Path.to_string
       |> Option.value ~default:"none");
    (* Interpret on client side via Processed.of_db_entry *)
    let processed = Merlin.Processed.of_db_entry resolved in
    let file = Path.Build.of_string "default/lib/foo.ml" in
    (match Merlin.Processed.get processed ~file with
     | None -> print_endline "not found"
     | Some sexp ->
       let root = Path.to_absolute_filename Path.root in
       let s = Sexp.to_string sexp in
       let normalized =
         String.split_lines s
         |> List.map ~f:(fun line ->
           (* Replace workspace root for deterministic expect output *)
           let re = Re.compile (Re.str root) in
           Re.replace_string re ~by:"<ROOT>" line)
         |> String.concat ~sep:"\n"
       in
       print_endline normalized);
    (* Verify live reader observes subsequent rw writes without reopening *)
    let exe_entry_v2 = { exe_entry with flags = [ "-g" ] } in
    Merlin_db.write_stanza
      rw
      ~ctx
      ~dir:(Path.Source.of_string "bin")
      ~ident:"exe-main"
      ~melange_stdlib_dir:None
      ~libs:[]
      ~stanza:Nonempty_list.[ exe_entry_v2 ];
    (match
       Merlin_db.read_stanza ro ~ctx ~dir:(Path.Source.of_string "bin") ~ident:"exe-main"
     with
     | Ok (Some r) ->
       let entry = Nonempty_list.hd r in
       Printf.printf "live flags: %s\n" (String.concat ~sep:" " entry.stanza.flags)
     | Ok None | Error _ -> print_endline "unexpected");
    Merlin_db.close_ro ro;
    Merlin_db.close_rw rw);
  [%expect
    {|
    { contexts = 1; indexes = 2; dialects = 2; libs = 2; stanzas = 2 }
    ocaml stdlib: /fake/stdlib
    melange stdlib: /fake/melange
    ((INDEX <ROOT>/_build/default/.a.objs/cctx.ocaml-index) (STDLIB /fake/stdlib) (SOURCE_ROOT <ROOT>) (EXCLUDE_QUERY_DIR) (B <ROOT>/_build/default/lib/.mylib.objs/byte) (B <ROOT>/_build/default/shared/.shared.objs/public_cmi) (CMT <ROOT>/_build/default/shared/.shared.objs/byte) (S <ROOT>/lib) (S <ROOT>/shared) (BH <ROOT>/_build/default/hid/.hid.objs/byte) (BH <ROOT>/_build/default/shared/.shared.objs/byte) (SH <ROOT>/hid) (FLG (-w +a)) (FLG (-ppx "/fake/ppx.exe --as-ppx")) (FLG (-open Mylib)) (UNIT_NAME mylib__Foo) (SUFFIX ".re .rei") (PPX_DEPS /fake/ppx.exe) (USE_PPX_CACHE))
    live flags: -g
    |}]
;;

let%expect_test "directory prefix isolation and multi-context isolation" =
  with_temp_root (fun ~db_dir ~src_root:_ ->
    let rw = Merlin_db.open_rw ~dir:db_dir in
    let mk dir ident =
      let entry =
        sample_stanza
          ~for_:Ocaml
          ~obj_dir:(Path.build (Path.Build.of_string "default/.x.objs/byte"))
          ~more_src_dirs:[ Path.Source.of_string dir ]
          ~direct_requires:[]
          ~implicit_transitive_deps:Implicit_transitive_deps.Enabled
          ~flags:[]
          ~modules:[]
          ~pp_config:(Module_reference.Per_item.for_all None)
          ~pp_deps:None
      in
      entry, ident
    in
    let write ctx dir ident =
      let entry, ident = mk dir ident in
      Merlin_db.write_stanza
        rw
        ~ctx
        ~dir:(Path.Source.of_string dir)
        ~ident
        ~melange_stdlib_dir:None
        ~libs:[]
        ~stanza:Nonempty_list.[ entry ]
    in
    let default = Context_name.default in
    let alt = Context_name.of_string "alt" in
    write default "." "lib-root";
    write default "foo" "lib-foo";
    write default "foo" "exe-foo";
    write default "foo/bar" "lib-foobar";
    write default "foo_bar" "lib-foo_bar";
    write alt "foo" "lib-alt-foo";
    let ro =
      match Merlin_db.open_ro ~dir:db_dir with
      | Ok (Some ro) -> ro
      | Ok None | Error _ -> failwith "expected ro"
    in
    let list_dir ctx dir =
      match Merlin_db.read_dir ro ~ctx ~dir:(Path.Source.of_string dir) with
      | Ok entries -> List.map entries ~f:fst |> String.concat ~sep:", "
      | Error msg -> "ERROR: " ^ msg
    in
    Printf.printf "default [.]: %s\n" (list_dir default ".");
    Printf.printf "default [foo]: %s\n" (list_dir default "foo");
    Printf.printf "default [foo/bar]: %s\n" (list_dir default "foo/bar");
    Printf.printf "default [foo_bar]: %s\n" (list_dir default "foo_bar");
    Printf.printf "alt [foo]: %s\n" (list_dir alt "foo");
    Printf.printf
      "stats: %s\n"
      (Dyn.to_string (Merlin_db.Stats.to_dyn (Merlin_db.stats ro)));
    Merlin_db.close_ro ro;
    Merlin_db.close_rw rw);
  [%expect
    {|
    default [.]: lib-root
    default [foo]: exe-foo, lib-foo
    default [foo/bar]: lib-foobar
    default [foo_bar]: lib-foo_bar
    alt [foo]: lib-alt-foo
    stats: { contexts = 0; indexes = 0; dialects = 0; libs = 0; stanzas = 6 }
    |}]
;;

let%expect_test "incompatible schema version returns error on ro and resets on rw" =
  with_temp_root (fun ~db_dir ~src_root:_ ->
    let ctx = Context_name.default in
    let rw = Merlin_db.open_rw ~dir:db_dir in
    let entry =
      sample_stanza
        ~for_:Ocaml
        ~obj_dir:(Path.build (Path.Build.of_string "default/.x.objs/byte"))
        ~more_src_dirs:[ Path.Source.root ]
        ~direct_requires:[]
        ~implicit_transitive_deps:Implicit_transitive_deps.Enabled
        ~flags:[]
        ~modules:[]
        ~pp_config:(Module_reference.Per_item.for_all None)
        ~pp_deps:None
    in
    Merlin_db.write_stanza
      rw
      ~ctx
      ~dir:Path.Source.root
      ~ident:"lib-x"
      ~melange_stdlib_dir:None
      ~libs:[]
      ~stanza:Nonempty_list.[ entry ];
    Merlin_db.close_rw rw;
    (* Corrupt schema_version in meta map *)
    let env = Lmdb.Env.create Lmdb.Rw ~max_maps:8 (Path.to_string db_dir) in
    let meta =
      Lmdb.Map.open_existing
        Lmdb.Map.Nodup
        ~key:Lmdb.Conv.string
        ~value:Lmdb.Conv.string
        ~name:"meta"
        env
    in
    Lmdb.Map.set meta "schema_version" "999";
    Lmdb.Env.close env;
    (match Merlin_db.open_ro ~dir:db_dir with
     | Ok _ -> print_endline "unexpected Ok"
     | Error msg -> Printf.printf "ro error: %s\n" msg);
    (* Reopening rw resets incompatible maps cleanly *)
    let rw = Merlin_db.open_rw ~dir:db_dir in
    Merlin_db.close_rw rw;
    let ro =
      match Merlin_db.open_ro ~dir:db_dir with
      | Ok (Some ro) -> ro
      | Ok None | Error _ -> failwith "expected ro after reset"
    in
    Printf.printf
      "after reset: %s\n"
      (Dyn.to_string (Merlin_db.Stats.to_dyn (Merlin_db.stats ro)));
    Merlin_db.close_ro ro);
  [%expect
    {|
    ro error: The current Merlin configuration has been generated by another, incompatible, version of Dune. Please rebuild the project. (Using the same version of Dune as the one running the 'ocaml-merlin' server.)
    after reset: { contexts = 0; indexes = 0; dialects = 0; libs = 0; stanzas = 0 }
    |}]
;;

let%expect_test "use_hidden_includes false keeps cmt_dirs separate from BH" =
  with_temp_root (fun ~db_dir ~src_root:_ ->
    let ctx = Context_name.default in
    let rw = Merlin_db.open_rw ~dir:db_dir in
    Merlin_db.write_project
      rw
      ~ctx
      ~mode:Ocaml
      ~project_root:Path.Source.root
      ~context_info:
        { Merlin_db.Context_info.ocaml_stdlib_dir =
            Some (Path.external_ (Path.External.of_string "/fake/stdlib"))
        ; melange_stdlib_dir = None
        ; use_hidden_includes = false
        }
      ~indexes:[]
      ~dialects:{ Merlin_db.Dialect_info.extensions = []; readers = String.Map.empty };
    let dep =
      { Merlin_db.Lib_entry.public_obj_dir =
          Path.build (Path.Build.of_string "default/dep/.dep.objs/public_cmi")
      ; cmt_dir = Some (Path.build (Path.Build.of_string "default/dep/.dep.objs/byte"))
      ; src_dirs = [ Path.source (Path.Source.of_string "dep") ]
      ; requires = []
      }
    in
    let stanza_entry =
      sample_stanza
        ~for_:Ocaml
        ~obj_dir:(Path.build (Path.Build.of_string "default/app/.app.objs/byte"))
        ~more_src_dirs:[ Path.Source.of_string "app" ]
        ~direct_requires:[ "L:dep\000dep" ]
        ~implicit_transitive_deps:Implicit_transitive_deps.Enabled
        ~flags:[]
        ~modules:
          [ { Merlin_db.Module_entry.opens = []
            ; module_path = Nonempty_list.[ Module_name.of_checked_string "App" ]
            ; unit_name = "app"
            ; sources =
                [ { Merlin_db.Source.path = Path.Build.of_string "default/app/app.ml"
                  ; kind = Ml_kind.Impl
                  }
                ]
            }
          ]
        ~pp_config:(Module_reference.Per_item.for_all None)
        ~pp_deps:None
    in
    Merlin_db.write_stanza
      rw
      ~ctx
      ~dir:(Path.Source.of_string "app")
      ~ident:"lib-app"
      ~melange_stdlib_dir:None
      ~libs:[ Compilation_mode.Ocaml, "L:dep\000dep", dep ]
      ~stanza:Nonempty_list.[ stanza_entry ];
    let ro =
      match Merlin_db.open_ro ~dir:db_dir with
      | Ok (Some ro) -> ro
      | Ok None | Error _ -> failwith "expected ro"
    in
    let resolved =
      match
        Merlin_db.read_stanza ro ~ctx ~dir:(Path.Source.of_string "app") ~ident:"lib-app"
      with
      | Ok (Some r) -> r
      | Ok None | Error _ -> failwith "expected stanza"
    in
    let processed = Merlin.Processed.of_db_entry resolved in
    let file = Path.Build.of_string "default/app/app.ml" in
    (match Merlin.Processed.get processed ~file with
     | None -> print_endline "not found"
     | Some (Sexp.List items) ->
       List.iter items ~f:(function
         | Sexp.List (Atom (("B" | "CMT" | "BH") as tag) :: _) -> Printf.printf "%s\n" tag
         | _ -> ())
     | Some (Atom _) -> ());
    Merlin_db.close_ro ro;
    Merlin_db.close_rw rw);
  [%expect
    {|
    B
    B
    CMT
    |}]
;;

let%expect_test "map growth handles Full, reader Resized, and writer reopen" =
  with_temp_root (fun ~db_dir ~src_root:_ ->
    let ctx = Context_name.default in
    let big_dir = Path.Source.of_string "big" in
    let payload = String.make (40 * 1024) 'x' in
    let make_entry idx =
      sample_stanza
        ~for_:Ocaml
        ~obj_dir:
          (Path.build (Path.Build.of_string (Printf.sprintf "default/big/.m%d.objs" idx)))
        ~more_src_dirs:[ big_dir ]
        ~direct_requires:[]
        ~implicit_transitive_deps:Implicit_transitive_deps.Enabled
        ~flags:[ payload; Int.to_string idx ]
        ~modules:[]
        ~pp_config:(Module_reference.Per_item.for_all None)
        ~pp_deps:None
    in
    let rw = Merlin_db.open_rw ~dir:db_dir in
    Merlin_db.write_project
      rw
      ~ctx
      ~mode:Ocaml
      ~project_root:Path.Source.root
      ~context_info:
        { Merlin_db.Context_info.ocaml_stdlib_dir = None
        ; melange_stdlib_dir = None
        ; use_hidden_includes = true
        }
      ~indexes:[]
      ~dialects:{ Merlin_db.Dialect_info.extensions = []; readers = String.Map.empty };
    Merlin_db.write_stanza
      rw
      ~ctx
      ~dir:big_dir
      ~ident:"lib-0"
      ~melange_stdlib_dir:None
      ~libs:[]
      ~stanza:Nonempty_list.[ make_entry 0 ];
    (* Open reader before the database grows past its initial map size. *)
    let ro =
      match Merlin_db.open_ro ~dir:db_dir with
      | Ok (Some ro) -> ro
      | Ok None | Error _ -> failwith "expected ro"
    in
    Printf.printf
      "before resize: %s\n"
      (Dyn.to_string (Merlin_db.Stats.to_dyn (Merlin_db.stats ro)));
    (* Write ~6.4 MiB so the writer hits Full and doubles past 4 MiB. *)
    for i = 1 to 160 do
      Merlin_db.write_stanza
        rw
        ~ctx
        ~dir:big_dir
        ~ident:(Printf.sprintf "lib-%03d" i)
        ~melange_stdlib_dir:None
        ~libs:[]
        ~stanza:Nonempty_list.[ make_entry i ]
    done;
    (* Existing reader must transparently recover from Resized. *)
    Printf.printf
      "after first resize: %s\n"
      (Dyn.to_string (Merlin_db.Stats.to_dyn (Merlin_db.stats ro)));
    (match Merlin_db.read_stanza ro ~ctx ~dir:big_dir ~ident:"lib-160" with
     | Ok (Some Nonempty_list.[ { stanza = { flags = [ _; idx ]; _ }; _ } ]) ->
       Printf.printf "read lib-160: %s\n" idx
     | _ -> print_endline "unexpected read lib-160");
    Merlin_db.close_ro ro;
    Merlin_db.close_rw rw;
    (* Reopen writer and reader on the already-grown DB and grow past 8 MiB. *)
    let rw2 = Merlin_db.open_rw ~dir:db_dir in
    let ro2 =
      match Merlin_db.open_ro ~dir:db_dir with
      | Ok (Some ro) -> ro
      | Ok None | Error _ -> failwith "expected ro2"
    in
    for i = 161 to 320 do
      Merlin_db.write_stanza
        rw2
        ~ctx
        ~dir:big_dir
        ~ident:(Printf.sprintf "lib-%03d" i)
        ~melange_stdlib_dir:None
        ~libs:[]
        ~stanza:Nonempty_list.[ make_entry i ]
    done;
    Printf.printf
      "after reopen + second resize: %s\n"
      (Dyn.to_string (Merlin_db.Stats.to_dyn (Merlin_db.stats ro2)));
    (match Merlin_db.read_stanza ro2 ~ctx ~dir:big_dir ~ident:"lib-320" with
     | Ok (Some Nonempty_list.[ { stanza = { flags = [ _; idx ]; _ }; _ } ]) ->
       Printf.printf "read lib-320: %s\n" idx
     | _ -> print_endline "unexpected read lib-320");
    (match Merlin_db.read_dir ro2 ~ctx ~dir:big_dir with
     | Ok entries -> Printf.printf "read_dir count: %d\n" (List.length entries)
     | Error msg -> Printf.printf "read_dir error: %s\n" msg);
    Merlin_db.close_ro ro2;
    Merlin_db.close_rw rw2);
  [%expect
    {|
    before resize: { contexts = 1; indexes = 1; dialects = 1; libs = 0; stanzas = 1 }
    after first resize: { contexts = 1; indexes = 1; dialects = 1; libs = 0; stanzas = 161 }
    read lib-160: 160
    after reopen + second resize: { contexts = 1; indexes = 1; dialects = 1; libs = 0; stanzas = 321 }
    read lib-320: 320
    read_dir count: 321
    |}]
;;
