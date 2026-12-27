open Stdune
open Dune_tests_common
open Dyn

let () = init ()

let%expect_test "write through a read-only temporary file's creation descriptor" =
  let dir = Temp.create Dir ~prefix:"temp-fd" ~suffix:"test" in
  let perm = Permissions.Mode.create ~user:Permissions.read () in
  let content = String.make (128 * 8) 'x' ^ "\000\r\n\255" in
  let path, fd =
    Temp.String_path.temp_file_fd
      ~perm
      ~dir:(Path.to_string dir)
      ~prefix:"file"
      ~suffix:"test"
      ()
  in
  Exn.protectx fd ~finally:Fd.close ~f:(fun fd ->
    let mode =
      (Unix.fstat (Fd.unsafe_to_unix_file_descr fd)).st_perm |> Permissions.Mode.of_int
    in
    printfn "read-only: %b" (not (Permissions.test_any Permissions.write mode));
    Io.write_fd fd content |> Result.ok_exn;
    printfn
      "contents match: %b"
      (String.equal content (Io.read_file_exn (Path.of_string path))));
  [%expect
    {|
    read-only: true
    contents match: true
    |}]
;;

let%expect_test "Temp.clear_dir works" =
  let path = Temp.create Dir ~prefix:"dune" ~suffix:"unit_test" in
  Io.write_file_exn (Path.relative path "foo") "";
  let print () =
    Path.readdir_unsorted path |> Result.to_dyn (list Filename.to_dyn) opaque |> print_dyn
  in
  print ();
  Temp.clear_dir path;
  print ();
  [%expect
    {|
    Ok [ "foo" ]
    Ok []
  |}]
;;
