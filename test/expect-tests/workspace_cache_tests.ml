open Stdune
module Stats = Dune_engine.For_tests.Workspace_cache.Fs_memo.Stats

let%expect_test "time accessors" =
  let t =
    Stats.create
      ~mtime:(Time.of_ns 123_456_789)
      ~ctime:(Time.of_ns 987_654_321)
      ~size:0
      ~perm:0
      ~dev:0
      ~ino:0
  in
  Printf.printf "mtime: %d\n" (Stats.mtime t |> Time.to_ns);
  Printf.printf "ctime: %d\n" (Stats.ctime t |> Time.to_ns);
  [%expect
    {|
    mtime: 123456789
    ctime: 987654321 |}]
;;

let%expect_test "integer accessors" =
  let t =
    Stats.create
      ~mtime:(Time.of_ns 0)
      ~ctime:(Time.of_ns 0)
      ~size:42
      ~perm:0o755
      ~dev:17
      ~ino:29
  in
  Printf.printf "size: %d\n" (Stats.size t);
  Printf.printf "perm: %o\n" (Stats.perm t);
  Printf.printf "dev: %d\n" (Stats.dev t);
  Printf.printf "ino: %d\n" (Stats.ino t);
  [%expect
    {|
    size: 42
    perm: 755
    dev: 17
    ino: 29 |}]
;;
