let print_runtime_dir value =
  let env = function
    | "XDG_RUNTIME_DIR" -> value
    | _ -> None
  in
  let xdg = Xdg.create ~win32:false ~env () in
  match Xdg.runtime_dir xdg with
  | None -> print_endline "None"
  | Some s -> Printf.printf "Some %S\n" s
;;

let%expect_test "runtime_dir" =
  print_runtime_dir None;
  [%expect {| None |}];
  print_runtime_dir (Some "");
  [%expect {| Some "" |}];
  print_runtime_dir (Some ".");
  [%expect {| Some "." |}];
  print_runtime_dir (Some "relative/dir");
  [%expect {| Some "relative/dir" |}];
  print_runtime_dir (Some "/run/user/1000");
  [%expect {| Some "/run/user/1000" |}]
;;
