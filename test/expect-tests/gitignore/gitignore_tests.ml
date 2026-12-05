open Stdune

let git_bin =
  lazy
    (match Bin.which ~path:(Env_path.path Env.initial) "git" with
     | Some p -> Path.to_string p
     | None -> failwith "git executable not found in PATH")
;;

let clean_env =
  lazy
    (Env.initial
     |> Env.remove ~var:(Env.Var.of_string "GIT_DIR")
     |> Env.remove ~var:(Env.Var.of_string "GIT_WORK_TREE")
     |> Env.remove ~var:(Env.Var.of_string "GIT_INDEX_FILE")
     |> Env.remove ~var:(Env.Var.of_string "GIT_OBJECT_DIRECTORY")
     |> Env.remove ~var:(Env.Var.of_string "GIT_COMMON_DIR")
     |> Env.add ~var:(Env.Var.of_string "GIT_CONFIG_NOSYSTEM") ~value:"1"
     |> Env.add ~var:(Env.Var.of_string "GIT_CONFIG_GLOBAL") ~value:"/dev/null"
     |> Env.to_unix
     |> Array.of_list)
;;

let read_all ic =
  let buf = Buffer.create 256 in
  let rec loop () =
    match input_char ic with
    | c ->
      Buffer.add_char buf c;
      loop ()
    | exception End_of_file -> Buffer.contents buf
  in
  loop ()
;;

let run_git ~dir args =
  let git = Lazy.force git_bin in
  let argv = Array.of_list (git :: "-C" :: Path.to_string dir :: args) in
  let ic, oc, ec = Unix.open_process_args_full git argv (Lazy.force clean_env) in
  close_out oc;
  let stdout = read_all ic in
  let stderr = read_all ec in
  match Unix.close_process_full (ic, oc, ec) with
  | Unix.WEXITED 0 -> stdout
  | status ->
    let code =
      match status with
      | WEXITED n -> Printf.sprintf "exited %d" n
      | WSIGNALED n -> Printf.sprintf "signaled %d" n
      | WSTOPPED n -> Printf.sprintf "stopped %d" n
    in
    Printf.ksprintf
      failwith
      "git %s failed (%s): %s"
      (String.concat ~sep:" " args)
      code
      stderr
;;

let split_nul s =
  String.split_on_char s ~sep:'\000' |> List.filter ~f:(fun x -> not (String.is_empty x))
;;

let is_gitignore_path p =
  String.equal p ".gitignore" || String.ends_with ~suffix:"/.gitignore" p
;;

let write_file path content =
  Stdlib.Out_channel.with_open_bin (Path.to_string path) (fun oc ->
    Stdlib.Out_channel.output_string oc content)
;;

let git_classify ~gitignores ~files =
  let dir = Temp.create Dir ~prefix:"dune_gitignore_test" ~suffix:"" in
  Exn.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    ~f:(fun () ->
      ignore (run_git ~dir [ "init"; "-q" ] : string);
      List.iter gitignores ~f:(fun (rel_dir, content) ->
        let target_dir =
          if String.is_empty rel_dir then dir else Path.relative dir rel_dir
        in
        Path.mkdir_p target_dir;
        write_file (Path.relative target_dir ".gitignore") content);
      List.iter files ~f:(fun rel_file ->
        let full = Path.relative dir rel_file in
        Path.mkdir_p (Path.parent_exn full);
        write_file full "");
      let base_args =
        [ "-c"
        ; "core.excludesFile=/dev/null"
        ; "-c"
        ; "core.quotepath=false"
        ; "ls-files"
        ; "--others"
        ; "--exclude-standard"
        ; "-z"
        ]
      in
      let visible =
        run_git ~dir base_args
        |> split_nul
        |> List.filter ~f:(fun p -> not (is_gitignore_path p))
        |> List.sort ~compare:String.compare
      in
      let ignored =
        run_git
          ~dir
          [ "-c"
          ; "core.excludesFile=/dev/null"
          ; "-c"
          ; "core.quotepath=false"
          ; "ls-files"
          ; "--others"
          ; "--ignored"
          ; "--exclude-standard"
          ; "-z"
          ]
        |> split_nul
        |> List.filter ~f:(fun p -> not (is_gitignore_path p))
        |> List.sort ~compare:String.compare
      in
      visible, ignored)
;;

module Tree = struct
  type t =
    { files : string list
    ; dirs : t String.Map.t
    }

  let empty = { files = []; dirs = String.Map.empty }

  let rec add t = function
    | [] -> t
    | [ file ] -> { t with files = file :: t.files }
    | dir :: rest ->
      let dirs =
        String.Map.update t.dirs dir ~f:(fun sub ->
          let sub = Option.value sub ~default:empty in
          Some (add sub rest))
      in
      { t with dirs }
  ;;

  let of_files files =
    List.fold_left files ~init:empty ~f:(fun acc path ->
      add acc (String.split_on_char path ~sep:'/'))
  ;;

  let rec collect_all_files ~prefix t acc =
    let join name = if String.is_empty prefix then name else prefix ^ "/" ^ name in
    let acc = List.fold_left t.files ~init:acc ~f:(fun acc f -> join f :: acc) in
    String.Map.foldi t.dirs ~init:acc ~f:(fun dir sub acc ->
      collect_all_files ~prefix:(join dir) sub acc)
  ;;
end

let our_classify ~gitignores ~files =
  let gi_map =
    List.fold_left gitignores ~init:String.Map.empty ~f:(fun acc (rel_dir, content) ->
      String.Map.set acc rel_dir (Gitignore.parse content))
  in
  let tree = Tree.of_files files in
  let visible = ref [] in
  let ignored = ref [] in
  let rec walk ~prefix ~stack (node : Tree.t) =
    let stack =
      match String.Map.find gi_map prefix with
      | None -> stack
      | Some gi -> Gitignore.Stack.add stack gi
    in
    let join name = if String.is_empty prefix then name else prefix ^ "/" ^ name in
    List.iter node.files ~f:(fun name ->
      let full = join name in
      if Gitignore.Stack.is_ignored stack ~name ~is_dir:false
      then ignored := full :: !ignored
      else visible := full :: !visible);
    String.Map.iteri node.dirs ~f:(fun dir sub ->
      let full = join dir in
      if Gitignore.Stack.is_ignored stack ~name:dir ~is_dir:true
      then ignored := Tree.collect_all_files ~prefix:full sub !ignored
      else walk ~prefix:full ~stack:(Gitignore.Stack.descend stack ~dir) sub)
  in
  walk ~prefix:"" ~stack:Gitignore.Stack.empty tree;
  List.sort !visible ~compare:String.compare, List.sort !ignored ~compare:String.compare
;;

let check_tree ?(show = false) ~gitignores ~files () =
  let git_vis, git_ign = git_classify ~gitignores ~files in
  let our_vis, our_ign = our_classify ~gitignores ~files in
  let root_check_ok =
    match gitignores with
    | [ ("", content) ] ->
      let gi = Gitignore.parse content in
      let single_vis, single_ign =
        List.partition files ~f:(fun path ->
          not (Gitignore.is_ignored gi ~path ~is_dir:false))
      in
      let single_vis = List.sort single_vis ~compare:String.compare in
      let single_ign = List.sort single_ign ~compare:String.compare in
      List.equal String.equal single_vis git_vis
      && List.equal String.equal single_ign git_ign
    | _ -> true
  in
  if
    List.equal String.equal git_vis our_vis
    && List.equal String.equal git_ign our_ign
    && root_check_ok
  then
    if show
    then
      Printf.printf
        "MATCH\n  ignored: [%s]\n  visible: [%s]\n"
        (String.concat ~sep:"; " (List.map git_ign ~f:String.escaped))
        (String.concat ~sep:"; " (List.map git_vis ~f:String.escaped))
    else print_endline "OK"
  else (
    Printf.printf "MISMATCH!\n";
    Printf.printf
      "  git ignored: [%s]\n"
      (String.concat ~sep:"; " (List.map git_ign ~f:String.escaped));
    Printf.printf
      "  our ignored: [%s]\n"
      (String.concat ~sep:"; " (List.map our_ign ~f:String.escaped));
    Printf.printf
      "  git visible: [%s]\n"
      (String.concat ~sep:"; " (List.map git_vis ~f:String.escaped));
    Printf.printf
      "  our visible: [%s]\n"
      (String.concat ~sep:"; " (List.map our_vis ~f:String.escaped));
    if not root_check_ok
    then Printf.printf "  (single-file is_ignored also mismatched!)\n")
;;

let check ?show pattern files = check_tree ?show ~gitignores:[ "", pattern ] ~files ()

let%expect_test "basic patterns, extensions, and dotfiles" =
  check
    ~show:true
    "*.o\n*.cmo\nexact.txt\n"
    [ "a.o"
    ; "sub/b.o"
    ; "sub/deep/c.cmo"
    ; ".hidden.o"
    ; "a.ml"
    ; "exact.txt"
    ; "sub/exact.txt"
    ; "not_exact.txt"
    ];
  [%expect
    {|
    MATCH
      ignored: [.hidden.o; a.o; exact.txt; sub/b.o; sub/deep/c.cmo; sub/exact.txt]
      visible: [a.ml; not_exact.txt]
    |}]
;;

let%expect_test "comments, blank lines, bom, crlf, and trailing spaces" =
  let content =
    String.concat
      ~sep:"\r\n"
      [ "\xef\xbb\xbf# comment"
      ; "#! not a negation"
      ; ""
      ; "   "
      ; "\\#hash"
      ; "\\!bang"
      ; "  #indented"
      ; "inline #not-a-comment"
      ; "foo   "
      ; "bar\\   "
      ; "baz\\\\ "
      ; "qux\\\\\\ "
      ; "sp   \\ "
      ; "\t"
      ; "eof_cr\r"
      ]
  in
  check
    ~show:true
    content
    [ "# comment"
    ; "#hash"
    ; "!bang"
    ; "  #indented"
    ; "inline #not-a-comment"
    ; "inline"
    ; "foo"
    ; "foo "
    ; "bar "
    ; "bar"
    ; "baz\\"
    ; "baz\\ "
    ; "qux\\"
    ; "qux\\ "
    ; "sp   "
    ; "sp    "
    ; "\t"
    ; "eof_cr"
    ; "eof_cr\r"
    ; "keep"
    ];
  [%expect
    {|
    MATCH
      ignored: [\t;   #indented; !bang; #hash; bar ; baz\\; eof_cr; foo; inline #not-a-comment; qux\\ ; sp    ]
      visible: [# comment; bar; baz\\ ; eof_cr\r; foo ; inline; keep; qux\\; sp   ]
    |}]
;;

let%expect_test "negation, precedence, and allowlist" =
  check
    ~show:true
    "*.log\n!keep.log\nkeep.log\n!keep.log\n"
    [ "a.log"; "keep.log"; "sub/keep.log"; "sub/a.log"; "x.txt" ];
  [%expect
    {|
    MATCH
      ignored: [a.log; sub/a.log]
      visible: [keep.log; sub/keep.log; x.txt]
    |}];
  check
    ~show:true
    "*\n!*/\n!*.ml\n!dune\nsecret.ml\n"
    [ "a.ml"
    ; "secret.ml"
    ; "dune"
    ; "README.md"
    ; "src/b.ml"
    ; "src/secret.ml"
    ; "src/dune"
    ; "src/temp.tmp"
    ];
  [%expect
    {|
    MATCH
      ignored: [README.md; secret.ml; src/secret.ml; src/temp.tmp]
      visible: [a.ml; dune; src/b.ml; src/dune]
    |}];
  (* Multiple alternating polarity blocks *)
  check
    "*\n!a*\n!b*\nab*\n!abc\nabcd\n"
    [ "a"; "aa"; "ab"; "abc"; "abcd"; "b"; "bb"; "c" ];
  [%expect {| OK |}];
  (* Double bang, empty bang, negated hash *)
  check "*\n!!bang\n!\n!#hash\n" [ "!bang"; "bang"; "#hash"; "other" ];
  [%expect {| OK |}]
;;

let%expect_test "directories, anchoring, and trailing slashes" =
  (* Dir-only matches dirs anywhere, not files *)
  check ~show:true "build/\n" [ "build"; "sub/build/a"; "sub/deep/build/b"; "other/x" ];
  [%expect
    {|
    MATCH
      ignored: [sub/build/a; sub/deep/build/b]
      visible: [build; other/x]
    |}];
  (* Anchored dir-only *)
  check ~show:true "/build/\n" [ "build/a"; "sub/build/b" ];
  [%expect
    {|
    MATCH
      ignored: [build/a]
      visible: [sub/build/b]
    |}];
  (* Anchored file via leading / or interior / *)
  check
    ~show:true
    "/root.txt\na/b.txt\n/c/d.txt\n"
    [ "root.txt"; "sub/root.txt"; "a/b.txt"; "x/a/b.txt"; "c/d.txt"; "x/c/d.txt" ];
  [%expect
    {|
    MATCH
      ignored: [a/b.txt; c/d.txt; root.txt]
      visible: [sub/root.txt; x/a/b.txt; x/c/d.txt]
    |}];
  (* Cannot re-include file inside ignored directory *)
  check ~show:true "dir/\n!dir/keep\n" [ "dir/keep"; "dir/other"; "keep" ];
  [%expect
    {|
    MATCH
      ignored: [dir/keep; dir/other]
      visible: [keep]
    |}];
  (* Un-ignoring directory before re-including child *)
  check ~show:true "*\n!dir/\n!dir/keep\n" [ "a"; "dir/keep"; "dir/other" ];
  [%expect
    {|
    MATCH
      ignored: [a; dir/other]
      visible: [dir/keep]
    |}];
  (* Un-ignoring dir with and without trailing slash *)
  check "dir\n!dir/\n" [ "dir/a"; "other" ];
  [%expect {| OK |}];
  check "dir/\n!dir\n" [ "dir/a"; "other" ];
  [%expect {| OK |}];
  (* Unanchored negation inside dir/* vs dir/ *)
  check "sub/*\n!a\n" [ "sub/a"; "sub/b"; "a" ];
  [%expect {| OK |}];
  check "sub/\n!a\n" [ "sub/a"; "a" ];
  [%expect {| OK |}];
  (* Degenerate slashes *)
  check "/\n" [ "a"; "sub/b" ];
  [%expect {| OK |}];
  check "//\n" [ "a"; "sub/b" ];
  [%expect {| OK |}];
  check "foo//\n" [ "foo/a"; "sub/foo/a" ];
  [%expect {| OK |}];
  check "//foo\n" [ "foo"; "a/foo" ];
  [%expect {| OK |}];
  check "a//b\n" [ "a/b" ];
  [%expect {| OK |}];
  check "foo\\/\n" [ "foo/a"; "sub/foo/a" ];
  [%expect {| OK |}];
  check "a\\/b\n" [ "a/b"; "sub/a/b" ];
  [%expect {| OK |}];
  check "dir/   \n" [ "dir/a"; "other/a" ];
  [%expect {| OK |}];
  check "dir\\ /\n" [ "dir /a"; "dir/a" ];
  [%expect {| OK |}];
  check "a\\\\/\n" [ "a\\/x"; "a/x" ];
  [%expect {| OK |}]
;;

let%expect_test "double asterisk patterns" =
  check ~show:true "**/foo\n" [ "foo"; "a/foo"; "a/b/foo"; "afoo" ];
  [%expect
    {|
    MATCH
      ignored: [a/b/foo; a/foo; foo]
      visible: [afoo]
    |}];
  check ~show:true "**/foo\n" [ "foo/bar"; "a/foo/bar"; "afoo/bar" ];
  [%expect
    {|
    MATCH
      ignored: [a/foo/bar; foo/bar]
      visible: [afoo/bar]
    |}];
  (* bar/** ignores contents of bar, NOT bar itself, so !bar/keep works *)
  check
    ~show:true
    "bar/**\n!bar/keep\n"
    [ "bar/x"; "bar/sub/y"; "bar/keep"; "sub/bar/x"; "other" ];
  [%expect
    {|
    MATCH
      ignored: [bar/sub/y; bar/x]
      visible: [bar/keep; other; sub/bar/x]
    |}];
  check "bar/**\n" [ "bar"; "other" ];
  [%expect {| OK |}];
  (* a/**/b *)
  check ~show:true "a/**/b\n" [ "a/b"; "a/x/b"; "a/x/y/b"; "sub/a/b"; "ab"; "ax/b" ];
  [%expect
    {|
    MATCH
      ignored: [a/b; a/x/b; a/x/y/b]
      visible: [ab; ax/b; sub/a/b]
    |}];
  (* Variants of ** *)
  check "a/**/\n" [ "a/x"; "a/b/x"; "a/b/c/x" ];
  [%expect {| OK |}];
  check "a/**/b/\n" [ "a/b/x"; "a/c/b/x"; "a/d" ];
  [%expect {| OK |}];
  check "a/**/b/\n" [ "a/b"; "a/c/b" ];
  [%expect {| OK |}];
  check "**/\n" [ "a"; "sub/b"; "sub/deep/c" ];
  [%expect {| OK |}];
  check "/**/\n" [ "a"; "sub/b"; "sub/deep/c" ];
  [%expect {| OK |}];
  check "/**\n" [ "a"; "sub/b" ];
  [%expect {| OK |}];
  check "**\n" [ "a"; "sub/b" ];
  [%expect {| OK |}];
  check "**/**\n" [ "a"; "sub/b"; "sub/deep/c" ];
  [%expect {| OK |}];
  check "*/**\n" [ "x"; "a/x"; "a/b/x" ];
  [%expect {| OK |}];
  check "/**/foo\n" [ "foo"; "a/foo"; "a/b/foo" ];
  [%expect {| OK |}];
  check "**/a/**\n" [ "a/x"; "x/a/y"; "x/y/a/z/w"; "b" ];
  [%expect {| OK |}];
  check "**/a/**/b/**\n" [ "a/b/c"; "x/a/b/c"; "a/y/b/c/d"; "x/a/y/z/b/c/d"; "a/e" ];
  [%expect {| OK |}];
  check "a/**/**/b\n" [ "a/b"; "a/x/b"; "a/x/y/b" ];
  [%expect {| OK |}];
  (* Triple stars *)
  check "a/***/b\n" [ "a/b"; "a/x/b"; "a/x/y/b" ];
  [%expect {| OK |}];
  check "***/foo\n" [ "foo"; "a/foo"; "a/b/foo" ];
  [%expect {| OK |}];
  check "bar/***\n" [ "bar/x"; "bar/d/y"; "other" ];
  [%expect {| OK |}];
  (* Non-segment ** must not cross / *)
  check "a**b\n" [ "ab"; "axb"; "a/b"; "a/x/b"; "sub/axb" ];
  [%expect {| OK |}];
  check "foo/**bar\n" [ "foo/bar"; "foo/xbar"; "foo/x/bar"; "foo/x/ybar"; "sub/foo/bar" ];
  [%expect {| OK |}];
  check "foo**/bar\n" [ "foo/bar"; "foox/bar"; "foo/x/bar"; "foox/y/bar" ];
  [%expect {| OK |}];
  (* Escaped stars *)
  check "a\\*b\n" [ "a*b"; "axb" ];
  [%expect {| OK |}];
  check "a\\**b\n" [ "a*b"; "a*xb"; "axb" ];
  [%expect {| OK |}];
  check "a/\\**/b\n" [ "a/b"; "a/*/b"; "a/*x/b"; "a/x/b" ];
  [%expect {| OK |}]
;;

let%expect_test "wildcards, escapes, and leading dots" =
  check
    "*.txt\n?foo\n[!x]bar\n"
    [ ".foo.txt"; ".foo"; "afoo"; "a/.foo.txt"; "a/.foo"; ".bar"; "xbar"; "ybar" ];
  [%expect {| OK |}];
  check "a?b\n" [ "axb"; "a/b"; "ab" ];
  [%expect {| OK |}];
  check "a*b\n" [ "ab"; "axb"; "a/b" ];
  [%expect {| OK |}];
  check "\\a\\b\n" [ "ab"; "\\a\\b" ];
  [%expect {| OK |}];
  check "foo\\\n" [ "foo"; "foo\\" ];
  [%expect {| OK |}];
  check "foo\\\\\n" [ "foo"; "foo\\" ];
  [%expect {| OK |}]
;;

let%expect_test "bracket expressions and POSIX character classes" =
  check "[a-c]\n" [ "a"; "b"; "c"; "d" ];
  [%expect {| OK |}];
  check "[!a-c]\n" [ "a"; "d"; "x/d" ];
  [%expect {| OK |}];
  check "[^a-c]\n" [ "a"; "d"; "x/d" ];
  [%expect {| OK |}];
  check "a[!x]b\n" [ "ayb"; "axb"; "a/b" ];
  [%expect {| OK |}];
  check "[]a]\n" [ "]"; "a"; "b" ];
  [%expect {| OK |}];
  check "[!]]\n" [ "]"; "a" ];
  [%expect {| OK |}];
  check "[a-]\n[-b]\n" [ "a"; "b"; "-"; "c" ];
  [%expect {| OK |}];
  check "[a-c-f]\n" [ "a"; "b"; "c"; "d"; "e"; "f"; "-" ];
  [%expect {| OK |}];
  check "[\\]]\n[a\\-c]\n[\\\\]\n" [ "]"; "a"; "-"; "b"; "c"; "\\" ];
  [%expect {| OK |}];
  check "[a-\\d]\n" [ "a"; "b"; "c"; "d"; "\\" ];
  [%expect {| OK |}];
  check "[a/b]\n" [ "a"; "b"; "sub/a"; "x/b" ];
  [%expect {| OK |}];
  check "[z-a]\n" [ "z"; "a"; "m"; "-" ];
  [%expect {| OK |}];
  check "[z-a1]\n" [ "z"; "a"; "1"; "-" ];
  [%expect {| OK |}];
  check "[!z-a]\n" [ "z"; "a"; "m"; "1" ];
  [%expect {| OK |}];
  (* Malformed brackets match nothing *)
  check "[a-z\n" [ "a"; "[a-z" ];
  [%expect {| OK |}];
  check "[]\n" [ "a"; "[]" ];
  [%expect {| OK |}];
  check "[!]\n" [ "a"; "!" ];
  [%expect {| OK |}];
  check "[a-\n" [ "a"; "-" ];
  [%expect {| OK |}];
  (* Literal '[' inside bracket *)
  check "[[a]\n" [ "["; "a"; "b" ];
  [%expect {| OK |}];
  check "[[:a]\n" [ "["; ":"; "a"; "b" ];
  [%expect {| OK |}];
  check "[[:digit]\n" [ "["; ":"; "d"; "1"; "[[:digit]" ];
  [%expect {| OK |}];
  check "[[:alpha:]a-z]\n" [ "a"; "Z"; "0"; "_" ];
  [%expect {| OK |}];
  check "[a[:digit:]b]\n" [ "a"; "b"; "5"; "c" ];
  [%expect {| OK |}];
  (* Regex metacharacters must be literal *)
  check
    "foo+bar.txt\n(a|b).ml\na{1,2}\n^start$\na.b\n"
    [ "foo+bar.txt"
    ; "foooobar.txt"
    ; "foo+barXtxt"
    ; "(a|b).ml"
    ; "a.ml"
    ; "b.ml"
    ; "a{1,2}"
    ; "aa"
    ; "^start$"
    ; "start"
    ; "a.b"
    ; "axb"
    ];
  [%expect {| OK |}];
  (* Escaped wildcards, spaces, and negation interactions *)
  check
    "\\[a-z\\]\n\\*foo\nfoo\\*\n\\?bar\nfoo\\ bar\n\\   \n"
    [ "[a-z]"; "a"; "*foo"; "xfoo"; "foo*"; "foox"; "?bar"; "xbar"; "foo bar"; " "; "  " ];
  [%expect {| OK |}];
  check
    "*\n! foo\n  !bar\n!baz   \n!qux\\   \n!\\!bang\n!\\\n"
    [ "foo"; " foo"; "  !bar"; "!bar"; "baz"; "baz "; "qux"; "qux "; "!bang"; "other" ];
  [%expect {| OK |}];
  (* Single-segment star patterns and anchored /* *)
  check "a/*/b\n" [ "a/b"; "a/x/b"; "a/x/y/b" ];
  [%expect {| OK |}];
  check "/*\n!a/\n!a/keep\n" [ "root"; "a/keep"; "a/other" ];
  [%expect {| OK |}];
  (* UTF-8 bytes and case sensitivity *)
  check "Foo\ncafé.txt\n*.λ\n?a\n" [ "Foo"; "foo"; "FOO"; "café.txt"; "x.λ"; "éa"; "xa" ];
  [%expect {| OK |}];
  (* All 12 POSIX classes + negation + unknown + UTF-8 *)
  let sample_chars =
    [ "a"; "Z"; "0"; "9"; "f"; "F"; "g"; " "; "\t"; "_"; "!"; "~"; "é"; "λ" ]
  in
  List.iter
    [ "[[:alnum:]]\n"
    ; "[[:alpha:]]\n"
    ; "[[:blank:]]\n"
    ; "[[:digit:]]\n"
    ; "[[:graph:]]\n"
    ; "[[:lower:]]\n"
    ; "[[:print:]]\n"
    ; "[[:punct:]]\n"
    ; "[[:space:]]\n"
    ; "[[:upper:]]\n"
    ; "[[:xdigit:]]\n"
    ; "[![:digit:]]\n"
    ; "[[:digit:]-z]\n"
    ; "[[:unknown:]]\n"
    ]
    ~f:(fun pat -> check pat sample_chars);
  [%expect
    {|
    OK
    OK
    OK
    OK
    OK
    OK
    OK
    OK
    OK
    OK
    OK
    OK
    OK
    OK
    |}]
;;

let%expect_test "nested .gitignore files" =
  check_tree
    ~show:true
    ~gitignores:
      [ "", "*.log\n*.tmp\nignored_dir/\n"
      ; "sub", "!keep.log\n/local_only\n*.bak\n"
      ; "sub/deep", "!*.tmp\n*.log\n"
      ; "ignored_dir", "!cannot_revive\n"
      ]
    ~files:
      [ "a.log"
      ; "keep.log"
      ; "local_only"
      ; "x.bak"
      ; "sub/a.log"
      ; "sub/keep.log"
      ; "sub/local_only"
      ; "sub/x.bak"
      ; "sub/x.tmp"
      ; "sub/deep/keep.log"
      ; "sub/deep/local_only"
      ; "sub/deep/y.tmp"
      ; "sub/deep/z.bak"
      ; "ignored_dir/cannot_revive"
      ]
    ();
  [%expect
    {|
    MATCH
      ignored: [a.log; ignored_dir/cannot_revive; keep.log; sub/a.log; sub/deep/keep.log; sub/deep/z.bak; sub/local_only; sub/x.bak; sub/x.tmp]
      visible: [local_only; sub/deep/local_only; sub/deep/y.tmp; sub/keep.log; x.bak]
    |}];
  (* Empty / comment-only child .gitignore preserves parent rules *)
  check_tree
    ~gitignores:[ "", "*.log\n"; "sub", "# only a comment\n\n" ]
    ~files:[ "a.log"; "sub/b.log"; "sub/ok.ml" ]
    ();
  [%expect {| OK |}];
  (* Anchored negation in child vs parent rules *)
  check_tree
    ~gitignores:
      [ "", "*.o\nsub/*\na/b/c\n"; "sub", "!/keep.o\n!keep.txt\n"; "a", "!b/c\n" ]
    ~files:
      [ "root.o"
      ; "sub/keep.o"
      ; "sub/other.o"
      ; "sub/deep/keep.o"
      ; "sub/keep.txt"
      ; "sub/drop.txt"
      ; "a/b/c"
      ; "a/b/d"
      ]
    ();
  [%expect {| OK |}];
  (* Deeply nested multi-level override chain *)
  check_tree
    ~gitignores:
      [ "", "**/*\n!*/\n"
      ; "a", "!*.ml\n"
      ; "a/b", "generated_*.ml\n"
      ; "a/b/c", "!generated_keep.ml\n"
      ]
    ~files:
      [ "root.ml"
      ; "a/foo.ml"
      ; "a/foo.txt"
      ; "a/b/bar.ml"
      ; "a/b/generated_1.ml"
      ; "a/b/c/generated_1.ml"
      ; "a/b/c/generated_keep.ml"
      ; "a/b/c/other.txt"
      ]
    ();
  [%expect {| OK |}]
;;

let%expect_test "combinatorial matrix validated against git" =
  let files =
    [ "a"
    ; "b"
    ; "a.ml"
    ; "b.ml"
    ; ".dot"
    ; ".dot.ml"
    ; "sub/a"
    ; "sub/b.ml"
    ; "sub/.dot"
    ; "sub/deep/a"
    ; "sub/deep/b.ml"
    ; "sub/deep/c.o"
    ; "dir/keep.ml"
    ; "dir/drop.o"
    ; "dir/nested/keep.ml"
    ; "dir/nested/drop.o"
    ]
  in
  let rulesets =
    [ "*.o\n!dir/drop.o\n"
    ; "*.ml\n!/a.ml\n!sub/*.ml\n"
    ; "sub/**\n!sub/deep/\n!sub/deep/a\n"
    ; "**/deep/**\n!**/deep/b.ml\n"
    ; "dir/\n!dir/keep.ml\n"
    ; "*\n!*/\n!*.ml\ndir/nested/**\n!dir/nested/keep.ml\n"
    ; "a*\n!a.ml\n[a-b].ml\n!b.ml\n"
    ; "/*\n!sub/\n!dir/\n"
    ; "**\n!*.ml\n!*/\n"
    ; "sub/*\n!sub/deep/\n!sub/deep/*\n*.o\n"
    ]
  in
  List.iter rulesets ~f:(fun rules -> check rules files);
  [%expect
    {|
    OK
    OK
    OK
    OK
    OK
    OK
    OK
    OK
    OK
    OK
    |}]
;;

let%expect_test "realistic multi-rule .gitignore" =
  let realistic =
    {|
# Build artifacts
_build/
*.cm[ioxa]
*.cmxa
*.cmxs
*.[oa]
*.annot
*.install
!keep.install

# Editor & OS files
*~
.#*
*.sw[op]
.DS_Store
Thumbs.db

# Node / docs
**/node_modules/
doc/_html/**
!doc/_html/README.md

# Local scratch
/.scratch/
/result
/result-*
|}
  in
  check
    ~show:true
    realistic
    [ "_build/default/foo.exe"
    ; "src/a.ml"
    ; "src/a.cmo"
    ; "src/a.cmi"
    ; "src/a.o"
    ; "foo.install"
    ; "keep.install"
    ; "src/keep.install"
    ; "src/foo.ml~"
    ; "src/.#foo.ml"
    ; "src/foo.swo"
    ; ".DS_Store"
    ; "web/node_modules/pkg/index.js"
    ; "doc/_html/index.html"
    ; "doc/_html/README.md"
    ; ".scratch/ws/foo.ml"
    ; "sub/.scratch/keep.ml"
    ; "result"
    ; "result-2"
    ; "sub/result"
    ];
  [%expect
    {|
    MATCH
      ignored: [.DS_Store; .scratch/ws/foo.ml; _build/default/foo.exe; doc/_html/index.html; foo.install; result; result-2; src/.#foo.ml; src/a.cmi; src/a.cmo; src/a.o; src/foo.ml~; src/foo.swo; web/node_modules/pkg/index.js]
      visible: [doc/_html/README.md; keep.install; src/a.ml; src/keep.install; sub/.scratch/keep.ml; sub/result]
    |}]
;;

let%expect_test "API: to_re, match_entry, equal, empty" =
  let empty = Gitignore.parse "# comment\n\n   \n" in
  Printf.printf "empty is_empty: %b\n" (Gitignore.is_empty empty);
  Printf.printf "empty equal: %b\n" (Gitignore.equal empty Gitignore.empty);
  let gi = Gitignore.parse "*.log\n!keep.log\ndir/\n" in
  let re = Gitignore.to_re gi |> Re.compile in
  Printf.printf "to_re matches a.log: %b\n" (Re.execp re "a.log");
  Printf.printf "to_re matches keep.log: %b\n" (Re.execp re "keep.log");
  Printf.printf "to_re matches other.ml: %b\n" (Re.execp re "other.ml");
  List.iter
    [ "a.log", false
    ; "keep.log", false
    ; "other.ml", false
    ; "dir", false
    ; "dir", true
    ; "sub/dir", true
    ]
    ~f:(fun (path, is_dir) ->
      let status = Gitignore.match_entry gi ~path ~is_dir in
      Printf.printf
        "match_entry %s (is_dir=%b) = %s\n"
        path
        is_dir
        (Gitignore.Status.to_dyn status |> Dyn.to_string));
  [%expect
    {|
    empty is_empty: true
    empty equal: true
    to_re matches a.log: true
    to_re matches keep.log: true
    to_re matches other.ml: false
    match_entry a.log (is_dir=false) = Ignored
    match_entry keep.log (is_dir=false) = Unignored
    match_entry other.ml (is_dir=false) = Unmatched
    match_entry dir (is_dir=false) = Unmatched
    match_entry dir (is_dir=true) = Ignored
    match_entry sub/dir (is_dir=true) = Ignored
    |}]
;;
