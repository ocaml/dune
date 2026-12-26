open Stdune

let temp_dir ~prefix = Temp.create Dir ~prefix ~suffix:"test"

let%expect_test "read_file and write_file return results" =
  let dir = temp_dir ~prefix:"io" in
  let ok_io = function
    | Ok x -> x
    | Error _ -> assert false
  in
  List.iter [ true; false ] ~f:(fun binary ->
    Printf.printf "binary: %b\n" binary;
    let file = Path.relative dir (Bool.to_string binary) in
    let filename = Path.to_string file in
    let contents = "hello\n\000world\n" in
    let perm = Permissions.Mode.of_int 0o600 in
    Io.write_file ~binary ~perm file contents |> ok_io;
    let read = Io.String_path.read_file ~binary filename |> ok_io in
    Printf.printf "round trip: %b\n" (String.equal contents read);
    Printf.printf
      "permissions respected: %b\n"
      (Sys.win32 || Int.equal (Unix.stat filename).st_perm 0o600);
    Io.String_path.write_file ~binary ~perm filename "" |> ok_io;
    Printf.printf "truncated: %S\n" (Io.read_file ~binary file |> ok_io));
  [%expect
    {|
    binary: true
    round trip: true
    permissions respected: true
    truncated: ""
    binary: false
    round trip: true
    permissions respected: true
    truncated: ""
    |}]
;;

let%expect_test "read_file and write_file return IO errors" =
  let dir = temp_dir ~prefix:"io" in
  let missing = Path.relative dir "missing/file" in
  let print_io_error = function
    | Ok _ -> print_endline "unexpected success"
    | Error `Not_found -> print_endline "Not_found"
    | Error `Is_a_dir -> print_endline "Is_a_dir"
    | Error (`Other _) -> print_endline "Other"
  in
  let print_error = function
    | Ok _ -> print_endline "unexpected success"
    | Error (Unix.Unix_error _) -> print_endline "Unix_error"
    | Error (Sys_error _) -> print_endline "Sys_error"
    | Error exn -> print_endline (Printexc.to_string exn)
  in
  List.iter [ true; false ] ~f:(fun binary ->
    Printf.printf "binary: %b\n" binary;
    Io.read_file ~binary missing |> print_io_error;
    Io.write_file ~binary missing "contents" |> print_io_error;
    Io.String_path.read_file ~binary (Path.to_string dir) |> print_io_error;
    Io.String_path.write_file ~binary (Path.to_string dir) "contents" |> print_io_error;
    (match Io.read_file_exn ~binary missing with
     | _ -> print_endline "unexpected success"
     | exception exn -> print_error (Error exn));
    match Io.write_file_exn ~binary missing "contents" with
    | () -> print_endline "unexpected success"
    | exception exn -> print_error (Error exn));
  [%expect
    {|
    binary: true
    Not_found
    Not_found
    Is_a_dir
    Is_a_dir
    Unix_error
    Unix_error
    binary: false
    Not_found
    Not_found
    Is_a_dir
    Is_a_dir
    Unix_error
    Unix_error
    |}]
;;

let%expect_test "lines_of_file returns structured errors" =
  let dir = temp_dir ~prefix:"io-lines" in
  let file = Path.relative dir "lines" in
  let missing = Path.relative dir "missing" in
  let print_result label = function
    | Ok lines -> Printf.printf "%s: Ok [%s]\n" label (String.concat ~sep:"; " lines)
    | Error `Not_found -> Printf.printf "%s: Not_found\n" label
    | Error `Is_a_dir -> Printf.printf "%s: Is_a_dir\n" label
    | Error (`Other _) -> Printf.printf "%s: Other\n" label
  in
  Io.write_lines file [ "one"; "two" ];
  Io.lines_of_file file |> print_result "file";
  Io.String_path.lines_of_file (Path.to_string file) |> print_result "string_path";
  Io.lines_of_file missing |> print_result "missing";
  Io.lines_of_file dir |> print_result "dir";
  [%expect
    {|
    file: Ok [one; two]
    string_path: Ok [one; two]
    missing: Not_found
    dir: Is_a_dir
    |}]
;;

let%expect_test "with_file_in and with_lexbuf_from_file return structured errors" =
  let dir = temp_dir ~prefix:"io-with-file-in" in
  let file = Path.relative dir "file" in
  let missing = Path.relative dir "missing" in
  Io.write_file_exn file "hello\n";
  let print_result label = function
    | Ok s -> Printf.printf "%s: Ok %S\n" label s
    | Error `Not_found -> Printf.printf "%s: Not_found\n" label
    | Error `Is_a_dir -> Printf.printf "%s: Is_a_dir\n" label
    | Error (`Other _) -> Printf.printf "%s: Other\n" label
  in
  Io.with_file_in file ~f:input_line |> print_result "with_file_in file";
  Io.String_path.with_file_in (Path.to_string file) ~f:input_line
  |> print_result "with_file_in string_path";
  Io.with_file_in missing ~f:input_line |> print_result "with_file_in missing";
  Io.with_file_in dir ~f:input_line |> print_result "with_file_in dir";
  (match Io.with_file_in file ~f:(fun _ -> raise Exit) with
   | _ -> print_endline "unexpected return"
   | exception Exit -> print_endline "with_file_in user exn propagated");
  let read_lexbuf (lb : Lexing.lexbuf) =
    lb.refill_buff lb;
    Bytes.sub_string lb.lex_buffer ~pos:0 ~len:lb.lex_buffer_len
  in
  Io.with_lexbuf_from_file file ~f:read_lexbuf |> print_result "with_lexbuf file";
  Io.with_lexbuf_from_file missing ~f:read_lexbuf |> print_result "with_lexbuf missing";
  Io.with_lexbuf_from_file dir ~f:read_lexbuf |> print_result "with_lexbuf dir";
  (match Io.with_lexbuf_from_file file ~f:(fun _ -> raise Exit) with
   | _ -> print_endline "unexpected return"
   | exception Exit -> print_endline "with_lexbuf user exn propagated");
  [%expect
    {|
    with_file_in file: Ok "hello"
    with_file_in string_path: Ok "hello"
    with_file_in missing: Not_found
    with_file_in dir: Is_a_dir
    with_file_in user exn propagated
    with_lexbuf file: Ok "hello\n"
    with_lexbuf missing: Not_found
    with_lexbuf dir: Is_a_dir
    with_lexbuf user exn propagated
    |}]
;;

let%expect_test "file_line and file_lines return structured errors" =
  let dir = temp_dir ~prefix:"io-file-lines" in
  let file = Path.relative dir "lines" in
  let missing = Path.relative dir "missing" in
  Io.write_lines file [ "one"; "two"; "three" ];
  let print_line label = function
    | Ok line -> Printf.printf "%s: Ok %S\n" label line
    | Error `Not_found -> Printf.printf "%s: Not_found\n" label
    | Error `Is_a_dir -> Printf.printf "%s: Is_a_dir\n" label
    | Error `End_of_file -> Printf.printf "%s: End_of_file\n" label
    | Error (`Other _) -> Printf.printf "%s: Other\n" label
  in
  let print_lines label = function
    | Ok lines ->
      let formatted =
        String.concat_map lines ~sep:"; " ~f:(fun (n, s) -> Printf.sprintf "%s:%s" n s)
      in
      Printf.printf "%s: Ok [%s]\n" label formatted
    | Error `Not_found -> Printf.printf "%s: Not_found\n" label
    | Error `Is_a_dir -> Printf.printf "%s: Is_a_dir\n" label
    | Error `End_of_file -> Printf.printf "%s: End_of_file\n" label
    | Error (`Other _) -> Printf.printf "%s: Other\n" label
  in
  Io.file_line file 2 |> print_line "file_line ok";
  Io.String_path.file_line (Path.to_string file) 3 |> print_line "file_line string_path";
  Io.file_line file 4 |> print_line "file_line eof";
  Io.file_line missing 1 |> print_line "file_line missing";
  Io.file_line dir 1 |> print_line "file_line dir";
  Io.file_lines file ~start:2 ~stop:3 |> print_lines "file_lines ok";
  Io.file_lines file ~start:2 ~stop:5 |> print_lines "file_lines eof";
  Io.file_lines missing ~start:1 ~stop:2 |> print_lines "file_lines missing";
  Io.file_lines dir ~start:1 ~stop:2 |> print_lines "file_lines dir";
  [%expect
    {|
    file_line ok: Ok "two"
    file_line string_path: Ok "three"
    file_line eof: End_of_file
    file_line missing: Not_found
    file_line dir: Is_a_dir
    file_lines ok: Ok [2:two; 3:three]
    file_lines eof: End_of_file
    file_lines missing: Not_found
    file_lines dir: Is_a_dir
    |}]
;;

let%expect_test "write_fd returns errors without closing the descriptor" =
  let dir = temp_dir ~prefix:"io-fd" in
  let file = Path.relative dir "file" in
  Io.write_file_exn file "contents";
  Io.with_file_in_exn file ~f:(fun ic ->
    let fd = Unix.descr_of_in_channel ic |> Fd.unsafe_of_unix_file_descr in
    (match Io.write_fd fd "new contents" with
     | Error (Unix.Unix_error (EBADF, _, _)) -> print_endline "write error returned"
     | Error exn -> raise exn
     | Ok () -> print_endline "unexpected success");
    print_endline (input_line ic));
  [%expect
    {|
    write error returned
    contents
    |}]
;;

let%test_unit "close_both when flushing fails" =
  let fd_is_open fd =
    match Unix.fstat fd with
    | _ -> true
    | exception Unix.Unix_error (EBADF, _, _) -> false
  in
  if Sys.file_exists "/dev/full"
  then (
    let dir = temp_dir ~prefix:"close-both" in
    let file = Path.relative dir "input" in
    Io.write_file_exn file "contents";
    List.iter [ false; true ] ~f:(fun invalidate_input ->
      let ic = open_in_bin (Path.to_string file) in
      let oc = open_out_bin "/dev/full" in
      let output_fd = Unix.descr_of_out_channel oc in
      output_string oc "buffered output";
      (* Force a second cleanup failure alongside the output flush failure. *)
      if invalidate_input then Unix.close (Unix.descr_of_in_channel ic);
      Exn.protect
        ~finally:(fun () ->
          close_in_noerr ic;
          close_out_noerr oc)
        ~f:(fun () ->
          let result = Result.try_with (fun () -> Io.close_both (ic, oc)) in
          assert (result = Error (Sys_error "No space left on device"));
          assert (not (fd_is_open output_fd)))))
;;

let with_symlink_sandbox f =
  Temp.with_temp_dir
    ~parent_dir:(Path.of_string (Sys.getcwd ()))
    ~prefix:"symlink"
    ~suffix:"test"
    ~f:(fun dir -> f (Result.ok_exn dir))
;;

let%expect_test "portable symlink through symlinked dst dir" =
  with_symlink_sandbox (fun root ->
    let src = Path.relative root "src/file" in
    Path.mkdir_p (Path.parent_exn src);
    Io.write_file_exn src "contents";
    let dst =
      let real = Path.relative root "real/deeper" in
      let dst_parent = Path.relative real "self-in-path" in
      Path.mkdir_p dst_parent;
      let link = Path.relative root "link" in
      Unix.symlink (Path.to_string real) (Path.to_string link);
      Path.relative link "self-in-path/dune"
    in
    Io.portable_symlink ~overwrite:true ~src ~dst;
    print_endline (Io.read_file_exn dst));
  [%expect {| contents |}]
;;

let%expect_test "symlink destination observes changes to the source" =
  with_symlink_sandbox (fun dir ->
    let src = Path.relative dir "source" in
    let dst = Path.relative dir "destination" in
    Io.write_file_exn src "original";
    Io.portable_symlink ~overwrite:false ~src ~dst;
    print_endline (Io.read_file_exn dst);
    Io.write_file_exn src "updated";
    print_endline (Io.read_file_exn dst));
  [%expect
    {|
    original
    updated
    |}]
;;

let%expect_test "symlink overwrite also allows a missing destination" =
  with_symlink_sandbox (fun dir ->
    let src = Path.relative dir "source" in
    let dst = Path.relative dir "destination" in
    Io.write_file_exn src "contents";
    Io.portable_symlink ~overwrite:true ~src ~dst;
    let { Unix.st_kind; _ } = Unix.lstat (Path.to_string dst) in
    Printf.printf "symbolic link: %b\n" (st_kind = S_LNK);
    print_endline (Io.read_file_exn dst));
  [%expect
    {|
    symbolic link: true
    contents
    |}]
;;

let%expect_test "exclusive symlink rejects an identical target" =
  with_symlink_sandbox (fun dir ->
    let src = Path.relative dir "source" in
    let dst = Path.relative dir "destination" in
    Io.write_file_exn src "contents";
    Io.portable_symlink ~overwrite:false ~src ~dst;
    let target = Unix.readlink (Path.to_string dst) in
    (match Io.portable_symlink ~overwrite:false ~src ~dst with
     | () -> print_endline "unexpected success"
     | exception Unix.Unix_error (EEXIST, _, _) -> print_endline "EEXIST");
    Printf.printf
      "target unchanged: %b\n"
      (String.equal target (Unix.readlink (Path.to_string dst))));
  [%expect
    {|
    EEXIST
    target unchanged: true
    |}]
;;

let%expect_test "exclusive symlink preserves a different target" =
  with_symlink_sandbox (fun dir ->
    let src = Path.relative dir "source" in
    let other = Path.relative dir "other" in
    let dst = Path.relative dir "destination" in
    Io.write_file_exn src "replacement";
    Io.write_file_exn other "original";
    Io.portable_symlink ~overwrite:false ~src:other ~dst;
    (match Io.portable_symlink ~overwrite:false ~src ~dst with
     | () -> print_endline "unexpected success"
     | exception Unix.Unix_error (EEXIST, _, _) -> print_endline "EEXIST");
    Printf.printf "destination: %s\n" (Io.read_file_exn dst);
    Printf.printf "source: %s\n" (Io.read_file_exn src));
  [%expect
    {|
    EEXIST
    destination: original
    source: replacement
    |}]
;;

let%expect_test "exclusive symlink rejects a dangling destination" =
  with_symlink_sandbox (fun dir ->
    let src = Path.relative dir "source" in
    let dst = Path.relative dir "destination" in
    Io.write_file_exn src "contents";
    Unix.symlink "missing" (Path.to_string dst);
    (match Io.portable_symlink ~overwrite:false ~src ~dst with
     | () -> print_endline "unexpected success"
     | exception Unix.Unix_error (EEXIST, _, _) -> print_endline "EEXIST");
    print_endline (Unix.readlink (Path.to_string dst)));
  [%expect
    {|
    EEXIST
    missing
    |}]
;;

let%expect_test "overwriting an identical symlink is a no-op" =
  with_symlink_sandbox (fun dir ->
    let src = Path.relative dir "source" in
    let dst = Path.relative dir "destination" in
    Io.write_file_exn src "contents";
    Io.portable_symlink ~overwrite:false ~src ~dst;
    let saved = Path.relative dir "saved" in
    (* Pin the symlink's inode so unlinking and recreating [dst] cannot look
       like a no-op by recycling the inode number. *)
    Unix.link ~follow:false (Path.to_string dst) (Path.to_string saved);
    let { Unix.st_ino = before; _ } = Unix.lstat (Path.to_string saved) in
    Io.portable_symlink ~overwrite:true ~src ~dst;
    let { Unix.st_ino = after; _ } = Unix.lstat (Path.to_string dst) in
    Printf.printf "same inode: %b\n" (Int.equal before after);
    print_endline (Io.read_file_exn dst));
  [%expect
    {|
    same inode: true
    contents
    |}]
;;

let%expect_test "overwriting a symlink changes the link, not its referents" =
  with_symlink_sandbox (fun dir ->
    let src = Path.relative dir "source" in
    let other = Path.relative dir "other" in
    let dst = Path.relative dir "destination" in
    Io.write_file_exn src "replacement";
    Io.write_file_exn other "original";
    Io.portable_symlink ~overwrite:false ~src:other ~dst;
    let target = Unix.readlink (Path.to_string dst) in
    Io.portable_symlink ~overwrite:true ~src ~dst;
    Printf.printf
      "target changed: %b\n"
      (not (String.equal target (Unix.readlink (Path.to_string dst))));
    Printf.printf "destination: %s\n" (Io.read_file_exn dst);
    Printf.printf "original referent: %s\n" (Io.read_file_exn other);
    Printf.printf "new referent: %s\n" (Io.read_file_exn src));
  [%expect
    {|
    target changed: true
    destination: replacement
    original referent: original
    new referent: replacement
    |}]
;;

let%expect_test "overwriting a dangling symlink does not create its old target" =
  with_symlink_sandbox (fun dir ->
    let src = Path.relative dir "source" in
    let dst = Path.relative dir "destination" in
    let missing = Path.relative dir "missing" in
    Io.write_file_exn src "contents";
    Unix.symlink "missing" (Path.to_string dst);
    Io.portable_symlink ~overwrite:true ~src ~dst;
    print_endline (Io.read_file_exn dst);
    Printf.printf "old target created: %b\n" (Fpath.exists (Path.to_string missing)));
  [%expect
    {|
    contents
    old target created: false
    |}]
;;

let%expect_test "symlink overwrite does not replace a regular file" =
  with_symlink_sandbox (fun dir ->
    let src = Path.relative dir "source" in
    let dst = Path.relative dir "destination" in
    Io.write_file_exn src "source";
    Io.write_file_exn dst "destination";
    (match Io.portable_symlink ~overwrite:true ~src ~dst with
     | () -> print_endline "unexpected success"
     | exception Unix.Unix_error (EEXIST, _, _) -> print_endline "EEXIST");
    print_endline (Io.read_file_exn dst));
  [%expect
    {|
    EEXIST
    destination
    |}]
;;

let%expect_test "symlink overwrite preserves a directory and its contents" =
  with_symlink_sandbox (fun dir ->
    let src = Path.relative dir "source" in
    let dst = Path.relative dir "destination" in
    let marker = Path.relative dst "keep" in
    Io.write_file_exn src "source";
    Path.mkdir_p dst;
    Io.write_file_exn marker "original";
    (match Io.portable_symlink ~overwrite:true ~src ~dst with
     | () -> print_endline "unexpected success"
     | exception Unix.Unix_error (EEXIST, _, _) -> print_endline "EEXIST");
    print_endline (Io.read_file_exn marker));
  [%expect
    {|
    EEXIST
    original
    |}]
;;

let%expect_test "symlink creation does not create missing parent directories" =
  with_symlink_sandbox (fun dir ->
    let src = Path.relative dir "source" in
    let parent = Path.relative dir "missing" in
    let dst = Path.relative parent "destination" in
    Io.write_file_exn src "source";
    (match Io.portable_symlink ~overwrite:false ~src ~dst with
     | () -> print_endline "unexpected success"
     | exception Unix.Unix_error (ENOENT, _, _) -> print_endline "ENOENT");
    Printf.printf "parent created: %b\n" (Fpath.exists (Path.to_string parent)));
  [%expect
    {|
    ENOENT
    parent created: false
    |}]
;;

let%expect_test "symlink overwrite propagates a non-directory parent error" =
  with_symlink_sandbox (fun dir ->
    let src = Path.relative dir "source" in
    let parent = Path.relative dir "parent" in
    let dst = Path.relative parent "destination" in
    Io.write_file_exn src "source";
    Io.write_file_exn parent "original";
    (match Io.portable_symlink ~overwrite:true ~src ~dst with
     | () -> print_endline "unexpected success"
     | exception Unix.Unix_error (ENOTDIR, _, _) -> print_endline "ENOTDIR");
    print_endline (Io.read_file_exn parent));
  [%expect
    {|
    ENOTDIR
    original
    |}]
;;

let temp_dir () = temp_dir ~prefix:"copyfile"

let%expect_test "copy file simple" =
  let dir = temp_dir () in
  let src = Path.relative dir "initial" in
  let dst = Path.relative dir "final" in
  Io.write_file_exn src "foobarbaz";
  Io.copy_file_exn ~overwrite:true ~src ~dst ();
  print_endline (Io.read_file_exn dst);
  [%expect {| foobarbaz |}]
;;

let%expect_test "copy file overwrite" =
  let dir = temp_dir () in
  let src = Path.relative dir "initial" in
  let dst = Path.relative dir "final" in
  Io.write_file_exn src "foobarbaz";
  Io.write_file_exn dst "xxx";
  Io.copy_file_exn ~overwrite:true ~src ~dst ();
  print_endline (Io.read_file_exn dst);
  [%expect {| foobarbaz |}]
;;

let%expect_test "copy file chmod" =
  let dir = temp_dir () in
  let src = Path.relative dir "initial" in
  let dst = Path.relative dir "final" in
  Io.write_file_exn src "foobarbaz";
  let umask = Unix.umask 0o022 in
  Exn.protect
    ~f:(fun () ->
      Io.copy_file_exn
        ~overwrite:true
        ~chmod:(fun _ ->
          let open Permissions in
          Mode.create ~user:(read + write) ~group:(read + execute) ~other:read ())
        ~src
        ~dst
        ())
    ~finally:(fun () -> ignore (Unix.umask umask : int));
  print_endline (Io.read_file_exn dst);
  Printf.printf "permissions: %d\n" (Unix.stat (Path.to_string dst)).st_perm;
  [%expect
    {|
    foobarbaz
    permissions: 428 |}]
;;

let%expect_test "copy_file overwrite preserves permissions" =
  let run impl_name impl =
    Printf.printf "== %s ==\n" impl_name;
    Exn.protect
      ~finally:(fun () -> Io.set_copy_impl `Best)
      ~f:(fun () ->
        Io.set_copy_impl impl;
        let dir = temp_dir () in
        let copy_and_print label ~src_perm ?chmod () =
          let src = Path.relative dir (label ^ "-src") in
          let dst = Path.relative dir (label ^ "-dst") in
          Io.write_file_exn src "data";
          Unix.chmod (Path.to_string src) src_perm;
          Io.write_file_exn dst "old";
          Unix.chmod (Path.to_string dst) 0o600;
          Io.copy_file_exn ~overwrite:true ?chmod ~src ~dst ();
          Printf.printf "%s: %03o\n" label (Unix.stat (Path.to_string dst)).st_perm
        in
        copy_and_print "readonly" ~src_perm:0o444 ();
        copy_and_print "executable" ~src_perm:0o555 ();
        copy_and_print
          "chmod"
          ~src_perm:0o444
          ~chmod:(Permissions.add Permissions.write)
          ())
  in
  run "best" `Best;
  run "portable" `Portable;
  [%expect
    {|
    == best ==
    readonly: 444
    executable: 555
    chmod: 644
    == portable ==
    readonly: 444
    executable: 555
    chmod: 644
    |}]
;;

let%expect_test "copy file - no src" =
  let dir = temp_dir () in
  let src = Path.relative dir "initial" in
  let dst = Path.relative dir "final" in
  match Io.copy_file_exn ~overwrite:true ~src ~dst () with
  | () -> assert false
  | exception Sys_error s ->
    let s =
      let _, exn = String.lsplit2_exn s ~on:':' in
      sprintf "$PATH:%s" exn
    in
    print_endline s;
    [%expect {| $PATH: No such file or directory |}]
;;

let%expect_test "copy file - src is a directory" =
  let dir = temp_dir () in
  let src = Path.relative dir "initial" in
  let dst = Path.relative dir "final" in
  Unix.mkdir (Path.to_string src) 0o755;
  Io.copy_file_exn ~overwrite:true ~src ~dst ();
  [%expect.unreachable]
[@@expect.uncaught_exn {| (Sys_error "Is a directory") |}]
;;

let%expect_test "copy file - dst is a directory" =
  let dir = temp_dir () in
  let src = Path.relative dir "initial" in
  let dst = Path.relative dir "final" in
  Io.write_file_exn src "foobarbaz";
  Unix.mkdir (Path.to_string dst) 0o755;
  match Io.copy_file_exn ~overwrite:true ~src ~dst () with
  | _ -> assert false
  | exception Sys_error s ->
    let s =
      let _, exn = String.lsplit2_exn s ~on:':' in
      sprintf "$DIR:%s" exn
    in
    print_endline s;
    [%expect {| $DIR: Is a directory |}]
;;

let%expect_test "copy_file structured errors" =
  let print_result label = function
    | Ok () -> Printf.printf "%s: Ok\n" label
    | Error `Src_missing -> Printf.printf "%s: Src_missing\n" label
    | Error `Src_is_a_dir -> Printf.printf "%s: Src_is_a_dir\n" label
    | Error `Dst_is_a_dir -> Printf.printf "%s: Dst_is_a_dir\n" label
    | Error (`Src_error _) -> Printf.printf "%s: Src_error\n" label
    | Error (`Other _) -> Printf.printf "%s: Other\n" label
  in
  let run impl_name impl =
    Printf.printf "== %s ==\n" impl_name;
    Exn.protect
      ~finally:(fun () -> Io.set_copy_impl `Best)
      ~f:(fun () ->
        Io.set_copy_impl impl;
        let dir = temp_dir () in
        let src = Path.relative dir "src" in
        let dst = Path.relative dir "dst" in
        let sub = Path.relative dir "sub" in
        let loop = Path.relative dir "loop" in
        Io.copy_file ~overwrite:true ~src ~dst () |> print_result "missing src";
        let payload = String.make 150_000 'x' ^ "tail" in
        Io.write_file_exn src payload;
        Io.copy_file ~overwrite:true ~src ~dst () |> print_result "ok";
        assert (String.equal (Io.read_file_exn dst) payload);
        Io.copy_file ~overwrite:false ~src ~dst () |> print_result "dst exists";
        Unix.mkdir (Path.to_string sub) 0o755;
        Io.copy_file ~overwrite:true ~src:sub ~dst () |> print_result "src is dir";
        Io.copy_file ~overwrite:true ~src ~dst:sub () |> print_result "dst is dir";
        Unix.symlink "loop" (Path.to_string loop);
        Io.copy_file ~overwrite:true ~src:loop ~dst () |> print_result "cyclic src";
        if
          (not Sys.win32)
          && Unix.geteuid () <> 0
          && (impl = `Portable || Platform.OS.value = Linux)
        then (
          let unreadable = Path.relative dir "unreadable" in
          Io.write_file_exn unreadable "secret";
          Unix.chmod (Path.to_string unreadable) 0o000;
          Exn.protect
            ~finally:(fun () -> Unix.chmod (Path.to_string unreadable) 0o644)
            ~f:(fun () ->
              match Io.copy_file ~overwrite:true ~src:unreadable ~dst () with
              | Error (`Src_error _) -> ()
              | _ -> assert false)))
  in
  run "best" `Best;
  run "portable" `Portable;
  [%expect
    {|
    == best ==
    missing src: Src_missing
    ok: Ok
    dst exists: Other
    src is dir: Src_is_a_dir
    dst is dir: Dst_is_a_dir
    cyclic src: Src_error
    == portable ==
    missing src: Src_missing
    ok: Ok
    dst exists: Other
    src is dir: Src_is_a_dir
    dst is dir: Dst_is_a_dir
    cyclic src: Src_error
    |}]
;;

let%expect_test "copy_file_exn ~overwrite:false raises EEXIST" =
  let run impl_name impl =
    Exn.protect
      ~finally:(fun () -> Io.set_copy_impl `Best)
      ~f:(fun () ->
        Io.set_copy_impl impl;
        let dir = temp_dir () in
        let src = Path.relative dir "src" in
        let dst = Path.relative dir "dst" in
        Io.write_file_exn src "hello";
        Io.write_file_exn dst "existing";
        match Io.copy_file_exn ~overwrite:false ~src ~dst () with
        | () -> Printf.printf "%s: unexpected ok\n" impl_name
        | exception Unix.Unix_error (Unix.EEXIST, _, _) ->
          Printf.printf "%s: EEXIST\n" impl_name
        | exception exn -> Printf.printf "%s: %s\n" impl_name (Printexc.to_string exn))
  in
  run "best" `Best;
  run "portable" `Portable;
  [%expect
    {|
    best: EEXIST
    portable: EEXIST
    |}]
;;

let%expect_test "compare_files streams and matches String.compare" =
  let dir = temp_dir () in
  let file1 = Path.relative dir "a" in
  let file2 = Path.relative dir "b" in
  let check label s1 s2 =
    Io.write_file_exn file1 s1;
    Io.write_file_exn file2 s2;
    let expected = String.compare s1 s2 in
    let got_path = Io.compare_files file1 file2 in
    let got_string =
      Io.String_path.compare_files (Path.to_string file1) (Path.to_string file2)
    in
    let got_text = Io.compare_text_files file1 file2 in
    assert (Ordering.equal got_path expected);
    assert (Ordering.equal got_string expected);
    assert (Ordering.equal got_text expected);
    Printf.printf "%s: %s\n" label (Ordering.to_string got_path)
  in
  let chunk = String.make 8192 'a' in
  let big = String.make 150000 'a' in
  let big_diff_end = big ^ "b" in
  let big_diff_mid = String.make 100000 'a' ^ "b" ^ String.make 49999 'a' in
  check "empty" "" "";
  check "empty vs non-empty" "" "a";
  check "non-empty vs empty" "a" "";
  check "equal short" "abc" "abc";
  check "lt short" "abc" "abd";
  check "gt short" "abd" "abc";
  check "prefix lt" "abc" "abcd";
  check "prefix gt" "abcd" "abc";
  check "shorter but gt" "b" "aa";
  check "unsigned bytes" "\000\127" "\000\128";
  check "nul prefix" "\000a" "\000b";
  check "exact chunk equal" chunk chunk;
  check "exact chunk prefix" chunk (chunk ^ "x");
  check "multi-chunk equal" big big;
  check "multi-chunk diff mid" big big_diff_mid;
  check "multi-chunk diff mid rev" big_diff_mid big;
  check "multi-chunk prefix" big big_diff_end;
  Printf.printf "same file: %s\n" (Ordering.to_string (Io.compare_files file1 file1));
  [%expect
    {|
    empty: =
    empty vs non-empty: <
    non-empty vs empty: >
    equal short: =
    lt short: <
    gt short: >
    prefix lt: <
    prefix gt: >
    shorter but gt: >
    unsigned bytes: <
    nul prefix: <
    exact chunk equal: =
    exact chunk prefix: <
    multi-chunk equal: =
    multi-chunk diff mid: <
    multi-chunk diff mid rev: >
    multi-chunk prefix: <
    same file: =
    |}]
;;

let sorted_entries dir =
  match Path.readdir_unsorted dir with
  | Ok entries ->
    List.map entries ~f:Filename.to_string |> List.sort ~compare:String.compare
  | Error error -> Unix_error.Detailed.raise error
;;

let%expect_test "atomic write_file, write_lines, and String_path round trip" =
  let dir = Temp.create Dir ~prefix:"io-atomic" ~suffix:"test" in
  let ok_write = function
    | Ok () -> ()
    | Error _ -> assert false
  in
  List.iter [ true; false ] ~f:(fun binary ->
    Printf.printf "binary: %b\n" binary;
    let file = Path.relative dir (Printf.sprintf "file-%b" binary) in
    let filename = Path.to_string file in
    let contents = "hello\n\000world\n" in
    let perm = Permissions.Mode.of_int 0o600 in
    Io.write_file ~binary ~perm ~atomic:true file contents |> ok_write;
    let read = Io.String_path.read_file_exn ~binary filename in
    Printf.printf "round trip: %b\n" (String.equal contents read);
    Printf.printf
      "permissions respected: %b\n"
      (Sys.win32 || Int.equal (Unix.stat filename).st_perm 0o600);
    Io.String_path.write_file ~binary ~perm ~atomic:true filename "updated" |> ok_write;
    Printf.printf "updated: %S\n" (Io.read_file_exn ~binary file));
  let lines_file = Path.relative dir "lines" in
  Io.write_lines ~atomic:true lines_file [ "first"; "second" ];
  Printf.printf "lines: %S\n" (Io.read_file_exn lines_file);
  let ro_file = Path.relative dir "readonly" in
  Io.write_file_exn
    ~perm:(Permissions.Mode.create ~user:Permissions.read ())
    ~atomic:true
    ro_file
    "old";
  Io.write_file_exn ~atomic:true ro_file "new";
  Printf.printf "readonly overwritten: %S\n" (Io.read_file_exn ro_file);
  let prev_cwd = Sys.getcwd () in
  Exn.protect
    ~finally:(fun () -> Sys.chdir prev_cwd)
    ~f:(fun () ->
      Sys.chdir (Path.to_string dir);
      Io.String_path.write_file_exn ~atomic:true "bare" "relative";
      Printf.printf "bare: %S\n" (Io.String_path.read_file_exn "bare"));
  Printf.printf "entries: %s\n" (String.concat ~sep:", " (sorted_entries dir));
  [%expect
    {|
    binary: true
    round trip: true
    permissions respected: true
    updated: "updated"
    binary: false
    round trip: true
    permissions respected: true
    updated: "updated"
    lines: "first\nsecond\n"
    readonly overwritten: "new"
    bare: "relative"
    entries: bare, file-false, file-true, lines, readonly
    |}]
;;

let%expect_test "atomic with_file_out stages safely and preserves target on failure" =
  let dir = Temp.create Dir ~prefix:"io-atomic-out" ~suffix:"test" in
  let file = Path.relative dir "target" in
  Io.write_file_exn file "original";
  let result =
    Io.with_file_out ~atomic:true file ~f:(fun oc ->
      output_string oc "staged";
      flush oc;
      let temp_entries =
        sorted_entries dir
        |> List.filter ~f:(fun name -> not (String.equal name "target"))
      in
      let valid_staging =
        match temp_entries with
        | [] -> true
        | [ name ] -> String.starts_with ~prefix:".#" name
        | _ -> false
      in
      Printf.printf "during write target: %S\n" (Io.read_file_exn file);
      Printf.printf "staging invisible or ignored: %b\n" valid_staging;
      "done")
  in
  Printf.printf "result: %S\n" result;
  Printf.printf "after write target: %S\n" (Io.read_file_exn file);
  Printf.printf "entries: %s\n" (String.concat ~sep:", " (sorted_entries dir));
  (match
     Io.with_file_out ~atomic:true file ~f:(fun oc ->
       output_string oc "partial";
       flush oc;
       raise Exit)
   with
   | () -> print_endline "unexpected success"
   | exception Exit -> print_endline "exception propagated");
  Printf.printf "after failure target: %S\n" (Io.read_file_exn file);
  Printf.printf "entries: %s\n" (String.concat ~sep:", " (sorted_entries dir));
  [%expect
    {|
    during write target: "original"
    staging invisible or ignored: true
    result: "done"
    after write target: "staged"
    entries: target
    exception propagated
    after failure target: "staged"
    entries: target
    |}]
;;

let%test_unit "linux atomic with_file_out creates no directory entry while writing" =
  match Platform.OS.value with
  | Linux ->
    let dir = Temp.create Dir ~prefix:"io-atomic-linux" ~suffix:"test" in
    let file = Path.relative dir "fresh" in
    Io.with_file_out ~atomic:true file ~f:(fun oc ->
      output_string oc "first";
      flush oc;
      assert (List.is_empty (sorted_entries dir)));
    assert (String.equal (Io.read_file_exn file) "first");
    assert (Poly.equal (sorted_entries dir) [ "fresh" ]);
    Io.with_file_out ~atomic:true file ~f:(fun oc ->
      output_string oc "second";
      flush oc;
      assert (Poly.equal (sorted_entries dir) [ "fresh" ]));
    assert (String.equal (Io.read_file_exn file) "second");
    assert (Poly.equal (sorted_entries dir) [ "fresh" ]);
    let aborted = Path.relative dir "aborted" in
    (match
       Io.with_file_out ~atomic:true aborted ~f:(fun oc ->
         output_string oc "never";
         flush oc;
         assert (Poly.equal (sorted_entries dir) [ "fresh" ]);
         raise Exit)
     with
     | () -> Code_error.raise "expected Exit" []
     | exception Exit -> ());
    assert (Poly.equal (sorted_entries dir) [ "fresh" ])
  | _ -> ()
;;

let%test_unit "atomic write replaces without disturbing open readers" =
  if not Sys.win32
  then (
    let dir = Temp.create Dir ~prefix:"io-atomic-replace" ~suffix:"test" in
    let file = Path.relative dir "data" in
    Io.write_file_exn file "before\n";
    let before_ino = (Unix.stat (Path.to_string file)).st_ino in
    Io.with_file_in_exn file ~f:(fun ic ->
      Io.write_file_exn ~atomic:true file "after\n";
      assert (String.equal (input_line ic) "before"));
    assert (String.equal (Io.read_file_exn file) "after\n");
    let after_ino = (Unix.stat (Path.to_string file)).st_ino in
    assert (not (Int.equal before_ino after_ino)))
;;

let%expect_test "atomic writes report errors and leave no temporary files" =
  let dir = Temp.create Dir ~prefix:"io-atomic-err" ~suffix:"test" in
  let missing = Path.relative dir "missing/file" in
  let subdir = Path.relative dir "subdir" in
  Path.mkdir_p subdir;
  let print_write_error = function
    | Ok () -> print_endline "unexpected success"
    | Error `Not_found -> print_endline "Not_found"
    | Error `Is_a_dir -> print_endline "Is_a_dir"
    | Error (`Other _) -> print_endline "Other"
  in
  let print_error = function
    | Ok _ -> print_endline "unexpected success"
    | Error (Unix.Unix_error _) -> print_endline "Unix_error"
    | Error (Sys_error _) -> print_endline "Sys_error"
    | Error exn -> print_endline (Printexc.to_string exn)
  in
  List.iter [ true; false ] ~f:(fun binary ->
    Printf.printf "binary: %b\n" binary;
    Io.write_file ~binary ~atomic:true missing "contents" |> print_write_error;
    Io.write_file ~binary ~atomic:true subdir "contents" |> print_write_error;
    match
      Io.with_file_out ~binary ~atomic:true subdir ~f:(fun oc -> output_string oc "x")
    with
    | () -> print_endline "unexpected success"
    | exception exn -> print_error (Error exn));
  Printf.printf "entries: %s\n" (String.concat ~sep:", " (sorted_entries dir));
  [%expect
    {|
    binary: true
    Not_found
    Is_a_dir
    Unix_error
    binary: false
    Not_found
    Is_a_dir
    Unix_error
    entries: subdir
    |}]
;;
