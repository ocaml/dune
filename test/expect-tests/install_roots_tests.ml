open Stdune
module Roots = Install.Roots

let env_of_list bindings =
  List.fold_left bindings ~init:Env.empty ~f:(fun env (var, value) ->
    Env.add env ~var:(Env.Var.of_string var) ~value)
;;

let print_env env = Env.to_unix env |> List.iter ~f:print_endline
let go a b = print_env (Roots.extend_env_concat_path_vars (env_of_list a) (env_of_list b))

(* For every variable in [path_vars], demonstrate the same prepend
   semantics. If a new var is added to [path_vars], this test pins
   the expected behaviour. *)
let%expect_test "every path var: b is prepended to a" =
  Env.Var.Set.iter Roots.path_vars ~f:(fun var ->
    let a = Env.add Env.empty ~var ~value:"/from/a" in
    let b = Env.add Env.empty ~var ~value:"/from/b" in
    let result = Roots.extend_env_concat_path_vars a b in
    Printf.printf
      "%s=%s\n"
      (Env.Var.to_string var)
      (Option.value (Env.get result var) ~default:"(none)"));
  [%expect
    {|
    CAML_LD_LIBRARY_PATH=/from/b:/from/a
    MANPATH=/from/b:/from/a
    OCAMLFIND_IGNORE_DUPS_IN=/from/b:/from/a
    OCAMLPATH=/from/b:/from/a
    OCAMLTOP_INCLUDE_PATH=/from/b:/from/a
    PATH=/from/b:/from/a
    |}]
;;

let%expect_test "non-path var: b overrides a" =
  go [ "FOO", "from_a" ] [ "FOO", "from_b" ];
  [%expect {| FOO=from_b |}]
;;

let%expect_test "path var: only a present, a preserved" =
  go [ "PATH", "/a/bin" ] [];
  [%expect {| PATH=/a/bin |}]
;;

let%expect_test "path var: only b present, b passed through" =
  go [] [ "PATH", "/b/bin" ];
  [%expect {| PATH=/b/bin |}]
;;

let%expect_test "path var: multi-dir b keeps its relative order when prepended" =
  go [ "PATH", "/a/bin" ] [ "PATH", "/b1/bin:/b2/bin:/b3/bin" ];
  [%expect {| PATH=/b1/bin:/b2/bin:/b3/bin:/a/bin |}]
;;

let%expect_test "path var: duplicate dirs are not deduplicated" =
  go [ "PATH", "/x" ] [ "PATH", "/x" ];
  [%expect {| PATH=/x:/x |}]
;;

let%expect_test "path var: empty value in b" =
  go [ "PATH", "/a/bin" ] [ "PATH", "" ];
  [%expect {| PATH=/a/bin |}]
;;

(* CR-someday Alizter: the trailing [:] in [/b/bin:] comes from
   [Bin.cons_path "/b/bin" ~_PATH:(Some "")], which treats only [None]
   as "no PATH" and so produces a trailing separator when the existing
   value is the empty string. POSIX reads the empty entry as the
   current directory, so this silently adds [.] to the search path. The
   fix belongs in [Bin.cons_path] (treat [Some ""] like [None]); we pin
   the current behaviour here. *)
let%expect_test "path var: empty value in a" =
  go [ "PATH", "" ] [ "PATH", "/b/bin" ];
  [%expect {| PATH=/b/bin: |}]
;;

let%expect_test "both inputs empty" =
  go [] [];
  [%expect {| |}]
;;
