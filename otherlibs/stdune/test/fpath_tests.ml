open Stdune

let%expect_test "making a directory for an existing file" =
  let dir = Temp.create Dir ~prefix:"fpath" ~suffix:"test" in
  let fn = Path.relative dir "foo" in
  Io.write_file_exn fn "";
  (* This does not error, but it will if it ends with a "/" on MacOS *)
  ignore (Fpath.mkdir (Path.to_string fn));
  [%expect {| |}];
  Path.mkdir_p fn;
  (* This in turn does not error *)
  [%expect {| |}]
;;

let%expect_test "is_root" =
  [ ""; "."; "/"; "foo/bar"; "/foo" ]
  |> List.iter ~f:(fun path -> printfn "Fpath.is_root %S = %b" path (Fpath.is_root path));
  [%expect
    {|
    Fpath.is_root "" = false
    Fpath.is_root "." = true
    Fpath.is_root "/" = true
    Fpath.is_root "foo/bar" = false
    Fpath.is_root "/foo" = false |}]
;;

let%expect_test "path with non-directory parent does not exist" =
  let dir = Temp.create Dir ~prefix:"fpath" ~suffix:"test" in
  let file = Path.relative dir "file" in
  let child = Path.relative file "child" in
  Io.write_file_exn file "";
  printfn "exists: %b" (Fpath.exists (Path.to_string child));
  printfn "is_directory: %b" (Fpath.is_directory (Path.to_string child));
  [%expect
    {|
    exists: false
    is_directory: false |}]
;;

let%expect_test "mkdir_p" =
  let test path =
    match Fpath.mkdir_p path with
    | exception exn -> Exn.to_dyn exn |> Dyn.to_string |> print_endline
    | res ->
      Fpath.dyn_of_mkdir_p_result res |> Dyn.to_string |> print_endline;
      if not (Sys.is_directory path) then print_endline "failed to create directory"
  in
  test "foo";
  [%expect {| Created |}];
  test "foo/bar";
  [%expect {| Created |}];
  test "x/y/z";
  [%expect {| Created |}];
  test "x/y/z";
  [%expect {| Already_exists |}];
  Io.String_path.write_file_exn "baz" "";
  test "baz";
  [%expect
    {|
    Already_exists
    failed to create directory
    |}];
  Unix.mkdir "dir" 0o777;
  Io.String_path.write_file_exn "dir/baz" "";
  test "dir/baz";
  [%expect
    {|
    Already_exists
    failed to create directory
    |}]
;;

let%expect_test "rename_noreplace" =
  let dir = Temp.create Dir ~prefix:"fpath" ~suffix:"rename_noreplace" in
  let src = Path.relative dir "src" in
  let dst = Path.relative dir "dst" in
  let show_result = function
    | `Ok -> "Ok"
    | `Already_exists -> "Already_exists"
    | `Unsupported -> "Unsupported"
  in
  Io.write_file_exn src "from-src";
  printfn
    "move: %s"
    (Fpath.rename_noreplace ~src:(Path.to_string src) ~dst:(Path.to_string dst)
     |> show_result);
  printfn "src exists: %b" (Fpath.exists (Path.to_string src));
  printfn "dst content: %s" (Io.read_file_exn dst);
  Io.write_file_exn src "second";
  printfn
    "existing dst: %s"
    (Fpath.rename_noreplace ~src:(Path.to_string src) ~dst:(Path.to_string dst)
     |> show_result);
  printfn "src content: %s" (Io.read_file_exn src);
  printfn "dst content: %s" (Io.read_file_exn dst);
  let missing = Path.relative (Path.relative dir "missing") "dst" in
  (match
     Fpath.rename_noreplace ~src:(Path.to_string src) ~dst:(Path.to_string missing)
   with
   | exception Unix.Unix_error (Unix.ENOENT, _, _) -> printfn "missing parent: ENOENT"
   | res -> printfn "missing parent: unexpected %s" (show_result res));
  [%expect
    {|
    move: Ok
    src exists: false
    dst content: from-src
    existing dst: Already_exists
    src content: second
    dst content: from-src
    missing parent: ENOENT
    |}]
;;

let%expect_test "rename" =
  let dir = Temp.create Dir ~prefix:"fpath" ~suffix:"rename" in
  let src = Path.relative dir "src" in
  let dst = Path.relative dir "dst" in
  let show_result = function
    | Ok () -> "Ok"
    | Error `Not_found -> "Error Not_found"
    | Error `Not_a_dir -> "Error Not_a_dir"
    | Error `Cross_device -> "Error Cross_device"
    | Error (`Other err) ->
      Printf.sprintf "Error %s" (Unix_error.Detailed.to_string_hum err)
  in
  Io.write_file_exn src "hello";
  printfn
    "move: %s"
    (Fpath.rename ~src:(Path.to_string src) ~dst:(Path.to_string dst) |> show_result);
  printfn "src exists: %b" (Fpath.exists (Path.to_string src));
  printfn "dst content: %s" (Io.read_file_exn dst);
  let missing = Path.relative dir "missing" in
  printfn
    "missing src: %s"
    (Fpath.rename ~src:(Path.to_string missing) ~dst:(Path.to_string dst) |> show_result);
  if not Sys.win32
  then (
    let under_file = Path.relative dst "child" in
    match Fpath.rename ~src:(Path.to_string under_file) ~dst:(Path.to_string src) with
    | Error `Not_a_dir -> ()
    | res -> printfn "unexpected: %s" (show_result res));
  [%expect
    {|
    move: Ok
    src exists: false
    dst content: hello
    missing src: Error Not_found
    |}]
;;
