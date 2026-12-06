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

let git_status_classify ~dir =
  let visible = ref [] in
  let ignored = ref [] in
  run_git
    ~dir
    [ "-c"
    ; "core.excludesFile=/dev/null"
    ; "-c"
    ; "core.quotepath=false"
    ; "status"
    ; "--porcelain=v1"
    ; "--ignored=traditional"
    ; "-uall"
    ; "-z"
    ]
  |> split_nul
  |> List.iter ~f:(fun entry ->
    match String.drop_prefix entry ~prefix:"?? " with
    | Some p -> if not (is_gitignore_path p) then visible := p :: !visible
    | None ->
      (match String.drop_prefix entry ~prefix:"!! " with
       | Some p -> if not (is_gitignore_path p) then ignored := p :: !ignored
       | None -> ()));
  List.sort !visible ~compare:String.compare, List.sort !ignored ~compare:String.compare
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
      git_status_classify ~dir)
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

let format_list xs = "[" ^ String.concat ~sep:"; " (List.map xs ~f:String.escaped) ^ "]"

let verify_against_git ~gitignores ~files =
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
  then Ok (git_vis, git_ign)
  else (
    Printf.printf "MISMATCH!\n";
    Printf.printf "  git ignored: %s\n" (format_list git_ign);
    Printf.printf "  our ignored: %s\n" (format_list our_ign);
    Printf.printf "  git visible: %s\n" (format_list git_vis);
    Printf.printf "  our visible: %s\n" (format_list our_vis);
    if not root_check_ok
    then Printf.printf "  (single-file is_ignored also mismatched!)\n";
    Error ())
;;

(* Validate against git and print both ignored and visible lists. *)
let check_tree ~gitignores ~files =
  match verify_against_git ~gitignores ~files with
  | Error () -> ()
  | Ok (vis, ign) ->
    Printf.printf "ignored: %s\nvisible: %s\n" (format_list ign) (format_list vis)
;;

let check_rules rules files = check_tree ~gitignores:[ "", rules ] ~files

(* Validate a concise single- or multi-line pattern against git and print
   a compact one-line summary of the ignored files. *)
let check_case pattern files =
  let label =
    pattern
    |> String.split_on_char ~sep:'\n'
    |> List.filter ~f:(fun s -> not (String.is_empty s))
    |> List.map ~f:(fun s -> String.escaped s)
    |> String.concat ~sep:" ; "
  in
  match verify_against_git ~gitignores:[ "", pattern ] ~files with
  | Error () -> Printf.printf "  (for pattern: %s)\n" label
  | Ok (_vis, ign) -> Printf.printf "%-20s => %s\n" label (format_list ign)
;;

let%expect_test "basic patterns, extensions, and dotfiles" =
  check_rules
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
  check_rules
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
    ignored: [\t;   #indented; !bang; #hash; bar ; baz\\; eof_cr; foo; inline #not-a-comment; qux\\ ; sp    ]
    visible: [# comment; bar; baz\\ ; eof_cr\r; foo ; inline; keep; qux\\; sp   ]
    |}]
;;

let%expect_test "negation, precedence, and allowlist" =
  (* Last matching rule wins *)
  check_rules
    "*.log\n!keep.log\nkeep.log\n!keep.log\n"
    [ "a.log"; "keep.log"; "sub/keep.log"; "sub/a.log"; "x.txt" ];
  [%expect
    {|
    ignored: [a.log; sub/a.log]
    visible: [keep.log; sub/keep.log; x.txt]
    |}];
  (* Allowlist pattern: ignore everything, re-include dirs and specific files *)
  check_rules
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
    ignored: [README.md; secret.ml; src/secret.ml; src/temp.tmp]
    visible: [a.ml; dune; src/b.ml; src/dune]
    |}];
  (* Multiple alternating polarity blocks and edge-case bangs *)
  check_case
    "*\n!a*\n!b*\nab*\n!abc\nabcd\n"
    [ "a"; "aa"; "ab"; "abc"; "abcd"; "b"; "bb"; "c" ];
  check_case "*\n!!bang\n!\n!#hash\n" [ "!bang"; "bang"; "#hash"; "other" ];
  check_case
    "*\n! foo\n  !bar\n!baz   \n!qux\\   \n!\\!bang\n!\\\n"
    [ "foo"; " foo"; "  !bar"; "!bar"; "baz"; "baz "; "qux"; "qux "; "!bang"; "other" ];
  [%expect
    {|
    * ; !a* ; !b* ; ab* ; !abc ; abcd => [ab; abcd; c]
    * ; !!bang ; ! ; !#hash => [bang; other]
    * ; ! foo ;   !bar ; !baz    ; !qux\\    ; !\\!bang ; !\\ => [  !bar; !bar; baz ; foo; other; qux]
    |}]
;;

let%expect_test "directories, anchoring, and trailing slashes" =
  (* Dir-only matches dirs anywhere, not files *)
  check_rules "build/\n" [ "build"; "sub/build/a"; "sub/deep/build/b"; "other/x" ];
  [%expect
    {|
    ignored: [sub/build/a; sub/deep/build/b]
    visible: [build; other/x]
    |}];
  (* Anchored dir-only and anchored files via leading or interior / *)
  check_rules "/build/\n" [ "build/a"; "sub/build/b" ];
  [%expect
    {|
    ignored: [build/a]
    visible: [sub/build/b]
    |}];
  check_rules
    "/root.txt\na/b.txt\n/c/d.txt\n"
    [ "root.txt"; "sub/root.txt"; "a/b.txt"; "x/a/b.txt"; "c/d.txt"; "x/c/d.txt" ];
  [%expect
    {|
    ignored: [a/b.txt; c/d.txt; root.txt]
    visible: [sub/root.txt; x/a/b.txt; x/c/d.txt]
    |}];
  (* Cannot re-include a file inside an ignored directory unless the dir is
     un-ignored first *)
  check_rules "dir/\n!dir/keep\n" [ "dir/keep"; "dir/other"; "keep" ];
  [%expect
    {|
    ignored: [dir/keep; dir/other]
    visible: [keep]
    |}];
  check_rules "*\n!dir/\n!dir/keep\n" [ "a"; "dir/keep"; "dir/other" ];
  [%expect
    {|
    ignored: [a; dir/other]
    visible: [dir/keep]
    |}];
  (* Un-ignoring dirs with/without trailing slash, and dir/* vs dir/ *)
  check_case "dir\n!dir/\n" [ "dir/a"; "other" ];
  check_case "dir/\n!dir\n" [ "dir/a"; "other" ];
  check_case "sub/*\n!a\n" [ "sub/a"; "sub/b"; "a" ];
  check_case "sub/\n!a\n" [ "sub/a"; "a" ];
  [%expect
    {|
    dir ; !dir/          => []
    dir/ ; !dir          => []
    sub/* ; !a           => [sub/b]
    sub/ ; !a            => [sub/a]
    |}];
  (* Degenerate, escaped, and space-adjacent slashes *)
  check_case "/\n" [ "a"; "sub/b" ];
  check_case "//\n" [ "a"; "sub/b" ];
  check_case "foo//\n" [ "foo/a"; "sub/foo/a" ];
  check_case "//foo\n" [ "foo"; "a/foo" ];
  check_case "a//b\n" [ "a/b" ];
  check_case "foo\\/\n" [ "foo/a"; "sub/foo/a" ];
  check_case "a\\/b\n" [ "a/b"; "sub/a/b" ];
  check_case "dir/   \n" [ "dir/a"; "other/a" ];
  check_case "dir\\ /\n" [ "dir /a"; "dir/a" ];
  check_case "a\\\\/\n" [ "a\\/x"; "a/x" ];
  [%expect
    {|
    /                    => []
    //                   => []
    foo//                => []
    //foo                => []
    a//b                 => []
    foo\\/               => []
    a\\/b                => [a/b]
    dir/                 => [dir/a]
    dir\\ /              => [dir /a]
    a\\\\/               => [a\\/x]
    |}]
;;

let%expect_test "double asterisk patterns" =
  check_rules "**/foo\n" [ "foo"; "a/foo"; "a/b/foo"; "afoo" ];
  [%expect
    {|
    ignored: [a/b/foo; a/foo; foo]
    visible: [afoo]
    |}];
  check_rules "**/foo\n" [ "foo/bar"; "a/foo/bar"; "afoo/bar" ];
  [%expect
    {|
    ignored: [a/foo/bar; foo/bar]
    visible: [afoo/bar]
    |}];
  (* bar/** ignores contents of bar, NOT bar itself, so !bar/keep works *)
  check_rules
    "bar/**\n!bar/keep\n"
    [ "bar/x"; "bar/sub/y"; "bar/keep"; "sub/bar/x"; "other" ];
  [%expect
    {|
    ignored: [bar/sub/y; bar/x]
    visible: [bar/keep; other; sub/bar/x]
    |}];
  check_rules "a/**/b\n" [ "a/b"; "a/x/b"; "a/x/y/b"; "sub/a/b"; "ab"; "ax/b" ];
  [%expect
    {|
    ignored: [a/b; a/x/b; a/x/y/b]
    visible: [ab; ax/b; sub/a/b]
    |}];
  (* Variants of **, ***, non-segment **, and escaped stars *)
  check_case "bar/**\n" [ "bar"; "other" ];
  check_case "a/**/\n" [ "a/x"; "a/b/x"; "a/b/c/x" ];
  check_case "a/**/b/\n" [ "a/b/x"; "a/c/b/x"; "a/d" ];
  check_case "a/**/b/\n" [ "a/b"; "a/c/b" ];
  check_case "**/\n" [ "a"; "sub/b"; "sub/deep/c" ];
  check_case "/**/\n" [ "a"; "sub/b"; "sub/deep/c" ];
  check_case "/**\n" [ "a"; "sub/b" ];
  check_case "**\n" [ "a"; "sub/b" ];
  check_case "**/**\n" [ "a"; "sub/b"; "sub/deep/c" ];
  check_case "*/**\n" [ "x"; "a/x"; "a/b/x" ];
  check_case "/**/foo\n" [ "foo"; "a/foo"; "a/b/foo" ];
  check_case "**/a/**\n" [ "a/x"; "x/a/y"; "x/y/a/z/w"; "b" ];
  check_case "**/a/**/b/**\n" [ "a/b/c"; "x/a/b/c"; "a/y/b/c/d"; "x/a/y/z/b/c/d"; "a/e" ];
  check_case "a/**/**/b\n" [ "a/b"; "a/x/b"; "a/x/y/b" ];
  check_case "a/***/b\n" [ "a/b"; "a/x/b"; "a/x/y/b" ];
  check_case "***/foo\n" [ "foo"; "a/foo"; "a/b/foo" ];
  check_case "bar/***\n" [ "bar/x"; "bar/d/y"; "other" ];
  check_case "a**b\n" [ "ab"; "axb"; "a/b"; "a/x/b"; "sub/axb" ];
  check_case
    "foo/**bar\n"
    [ "foo/bar"; "foo/xbar"; "foo/x/bar"; "foo/x/ybar"; "sub/foo/bar" ];
  check_case "foo**/bar\n" [ "foo/bar"; "foox/bar"; "foo/x/bar"; "foox/y/bar" ];
  check_case "a\\*b\n" [ "a*b"; "axb" ];
  check_case "a\\**b\n" [ "a*b"; "a*xb"; "axb" ];
  check_case "a/\\**/b\n" [ "a/b"; "a/*/b"; "a/*x/b"; "a/x/b" ];
  [%expect
    {|
    bar/**               => []
    a/**/                => [a/b/c/x; a/b/x]
    a/**/b/              => [a/b/x; a/c/b/x]
    a/**/b/              => []
    **/                  => [sub/b; sub/deep/c]
    /**/                 => [sub/b; sub/deep/c]
    /**                  => [a; sub/b]
    **                   => [a; sub/b]
    **/**                => [a; sub/b; sub/deep/c]
    */**                 => [a/b/x; a/x]
    /**/foo              => [a/b/foo; a/foo; foo]
    **/a/**              => [a/x; x/a/y; x/y/a/z/w]
    **/a/**/b/**         => [a/b/c; a/y/b/c/d; x/a/b/c; x/a/y/z/b/c/d]
    a/**/**/b            => [a/b; a/x/b; a/x/y/b]
    a/***/b              => [a/b; a/x/b; a/x/y/b]
    ***/foo              => [a/b/foo; a/foo; foo]
    bar/***              => [bar/d/y; bar/x]
    a**b                 => [ab; axb; sub/axb]
    foo/**bar            => [foo/bar; foo/xbar]
    foo**/bar            => [foo/bar; foox/bar]
    a\\*b                => [a*b]
    a\\**b               => [a*b; a*xb]
    a/\\**/b             => [a/*/b; a/*x/b]
    |}]
;;

let%expect_test "wildcards, escapes, regex literals, and UTF-8" =
  (* Wildcards match leading dots, never cross '/' *)
  check_case
    "*.txt\n?foo\n[!x]bar\n"
    [ ".foo.txt"; ".foo"; "afoo"; "a/.foo.txt"; "a/.foo"; ".bar"; "xbar"; "ybar" ];
  check_case "a?b\n" [ "axb"; "a/b"; "ab" ];
  check_case "a*b\n" [ "ab"; "axb"; "a/b" ];
  check_case "a/*/b\n" [ "a/b"; "a/x/b"; "a/x/y/b" ];
  check_case "/*\n!a/\n!a/keep\n" [ "root"; "a/keep"; "a/other" ];
  (* Backslash escapes *)
  check_case "\\a\\b\n" [ "ab"; "\\a\\b" ];
  check_case "foo\\\n" [ "foo"; "foo\\" ];
  check_case "foo\\\\\n" [ "foo"; "foo\\" ];
  check_case
    "\\[a-z\\]\n\\*foo\nfoo\\*\n\\?bar\nfoo\\ bar\n\\   \n"
    [ "[a-z]"; "a"; "*foo"; "xfoo"; "foo*"; "foox"; "?bar"; "xbar"; "foo bar"; " "; "  " ];
  (* Regex metacharacters must be treated literally *)
  check_case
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
  (* UTF-8 bytes and case sensitivity *)
  check_case
    "Foo\ncafé.txt\n*.λ\n?a\n"
    [ "Foo"; "foo"; "FOO"; "café.txt"; "x.λ"; "éa"; "xa" ];
  [%expect
    {|
    *.txt ; ?foo ; [!x]bar => [.bar; .foo; .foo.txt; a/.foo; a/.foo.txt; afoo; ybar]
    a?b                  => [axb]
    a*b                  => [ab; axb]
    a/*/b                => [a/x/b]
    /* ; !a/ ; !a/keep   => [root]
    \\a\\b               => [ab]
    foo\\                => []
    foo\\\\              => [foo\\]
    \\[a-z\\] ; \\*foo ; foo\\* ; \\?bar ; foo\\ bar ; \\    => [ ; *foo; ?bar; [a-z]; foo bar; foo*]
    foo+bar.txt ; (a|b).ml ; a{1,2} ; ^start$ ; a.b => [(a|b).ml; ^start$; a.b; a{1,2}; foo+bar.txt]
    Foo ; caf\195\169.txt ; *.\206\187 ; ?a => [Foo; caf\195\169.txt; x.\206\187; xa]
    |}]
;;

let%expect_test "bracket expressions and POSIX character classes" =
  (* Ranges, negation, leading ']' and '-', escapes, and inverted ranges *)
  check_case "[a-c]\n" [ "a"; "b"; "c"; "d" ];
  check_case "[!a-c]\n" [ "a"; "d"; "x/d" ];
  check_case "[^a-c]\n" [ "a"; "d"; "x/d" ];
  check_case "a[!x]b\n" [ "ayb"; "axb"; "a/b" ];
  check_case "[]a]\n" [ "]"; "a"; "b" ];
  check_case "[!]]\n" [ "]"; "a" ];
  check_case "[a-]\n[-b]\n" [ "a"; "b"; "-"; "c" ];
  check_case "[a-c-f]\n" [ "a"; "b"; "c"; "d"; "e"; "f"; "-" ];
  check_case "[\\]]\n[a\\-c]\n[\\\\]\n" [ "]"; "a"; "-"; "b"; "c"; "\\" ];
  check_case "[a-\\d]\n" [ "a"; "b"; "c"; "d"; "\\" ];
  check_case "[a/b]\n" [ "a"; "b"; "sub/a"; "x/b" ];
  check_case "[z-a]\n" [ "z"; "a"; "m"; "-" ];
  check_case "[z-a1]\n" [ "z"; "a"; "1"; "-" ];
  check_case "[!z-a]\n" [ "z"; "a"; "m"; "1" ];
  (* Malformed brackets match nothing *)
  check_case "[a-z\n" [ "a"; "[a-z" ];
  check_case "[]\n" [ "a"; "[]" ];
  check_case "[!]\n" [ "a"; "!" ];
  check_case "[a-\n" [ "a"; "-" ];
  (* Literal '[' inside bracket and combined classes *)
  check_case "[[a]\n" [ "["; "a"; "b" ];
  check_case "[[:a]\n" [ "["; ":"; "a"; "b" ];
  check_case "[[:digit]\n" [ "["; ":"; "d"; "1"; "[[:digit]" ];
  check_case "[[:alpha:]a-z]\n" [ "a"; "Z"; "0"; "_" ];
  check_case "[a[:digit:]b]\n" [ "a"; "b"; "5"; "c" ];
  [%expect
    {|
    [a-c]                => [a; b; c]
    [!a-c]               => [d; x/d]
    [^a-c]               => [d; x/d]
    a[!x]b               => [ayb]
    []a]                 => []; a]
    [!]]                 => [a]
    [a-] ; [-b]          => [-; a; b]
    [a-c-f]              => [-; a; b; c; f]
    [\\]] ; [a\\-c] ; [\\\\] => [-; \\; ]; a; c]
    [a-\\d]              => [a; b; c; d]
    [a/b]                => [a; b]
    [z-a]                => [z]
    [z-a1]               => [1; z]
    [!z-a]               => [1; a; m]
    [a-z                 => []
    []                   => []
    [!]                  => []
    [a-                  => []
    [[a]                 => [[; a]
    [[:a]                => [:; [; a]
    [[:digit]            => [:; [; d]
    [[:alpha:]a-z]       => [Z; a]
    [a[:digit:]b]        => [5; a; b]
    |}];
  (* All 12 POSIX classes + negation + range-after-class + unknown + UTF-8 *)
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
    ~f:(fun pat -> check_case pat sample_chars);
  [%expect
    {|
    [[:alnum:]]          => [0; 9; F; Z; a; f; g]
    [[:alpha:]]          => [F; Z; a; f; g]
    [[:blank:]]          => [\t;  ]
    [[:digit:]]          => [0; 9]
    [[:graph:]]          => [!; 0; 9; F; Z; _; a; f; g; ~]
    [[:lower:]]          => [a; f; g]
    [[:print:]]          => [ ; !; 0; 9; F; Z; _; a; f; g; ~]
    [[:punct:]]          => [!; _; ~]
    [[:space:]]          => [\t;  ]
    [[:upper:]]          => [F; Z]
    [[:xdigit:]]         => [0; 9; F; a; f]
    [![:digit:]]         => [\t;  ; !; F; Z; _; a; f; g; ~]
    [[:digit:]-z]        => [0; 9]
    [[:unknown:]]        => []
    |}]
;;

let%expect_test "nested .gitignore files" =
  check_tree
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
      ];
  [%expect
    {|
    ignored: [a.log; ignored_dir/cannot_revive; keep.log; sub/a.log; sub/deep/keep.log; sub/deep/z.bak; sub/local_only; sub/x.bak; sub/x.tmp]
    visible: [local_only; sub/deep/local_only; sub/deep/y.tmp; sub/keep.log; x.bak]
    |}];
  (* Empty / comment-only child .gitignore preserves parent rules *)
  check_tree
    ~gitignores:[ "", "*.log\n"; "sub", "# only a comment\n\n" ]
    ~files:[ "a.log"; "sub/b.log"; "sub/ok.ml" ];
  [%expect
    {|
    ignored: [a.log; sub/b.log]
    visible: [sub/ok.ml]
    |}];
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
      ];
  [%expect
    {|
    ignored: [root.o; sub/deep/keep.o; sub/drop.txt; sub/other.o]
    visible: [a/b/c; a/b/d; sub/keep.o; sub/keep.txt]
    |}];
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
      ];
  [%expect
    {|
    ignored: [a/b/c/generated_1.ml; a/b/c/other.txt; a/b/generated_1.ml; a/foo.txt; root.ml]
    visible: [a/b/bar.ml; a/b/c/generated_keep.ml; a/foo.ml]
    |}]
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
  let mismatches =
    List.fold_left rulesets ~init:0 ~f:(fun acc rules ->
      match verify_against_git ~gitignores:[ "", rules ] ~files with
      | Ok _ -> acc
      | Error () -> acc + 1)
  in
  Printf.printf
    "Validated %d rulesets across %d paths: %d mismatches\n"
    (List.length rulesets)
    (List.length files)
    mismatches;
  [%expect {| Validated 10 rulesets across 16 paths: 0 mismatches |}]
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
  check_rules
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

let standard_ocaml_probes =
  [ "src/main.ml"
  ; "src/main.mli"
  ; "src/main.cmo"
  ; "src/main.cmi"
  ; "src/main.cmx"
  ; "src/main.cmxa"
  ; "src/main.cmxs"
  ; "src/main.cma"
  ; "src/main.o"
  ; "src/main.a"
  ; "src/main.annot"
  ; "src/main.cmt"
  ; "src/main.cmti"
  ; "src/main.ml~"
  ; "src/.#main.ml"
  ; "src/main.swp"
  ; "src/main.swo"
  ; "src/dune"
  ; "dune"
  ; "dune-project"
  ; "Makefile"
  ; "foo.opam"
  ; "foo.install"
  ; ".merlin"
  ; ".DS_Store"
  ; "setup.ml"
  ; "config.status"
  ; "result"
  ; "a.out"
  ; "main.exe"
  ; "main.bc"
  ; "main.bc.js"
  ; "test/run.log"
  ; "test/tmp.tmp"
  ; "test/old.bak"
  ; "_build/default/main.exe"
  ; "_opam/bin/ocaml"
  ; "doc/_html/index.html"
  ; "node_modules/pkg/index.js"
  ; ".vscode/settings.json"
  ; "sub/.hidden.o"
  ]
;;

let is_valid_segment s =
  let len = String.length s in
  len > 0
  && (not (String.equal s "."))
  && (not (String.equal s ".."))
  && (not (String.equal s ".git"))
  && (not (String.equal s ".gitignore"))
  && (not (Char.equal s.[len - 1] ' '))
  && (not (Char.equal s.[len - 1] '.'))
  && String.for_all s ~f:(fun c ->
    let code = Char.code c in
    code >= 32
    && code < 127
    &&
    match c with
    | '/' | '\\' | '<' | '>' | ':' | '"' | '|' | '?' | '*' -> false
    | _ -> true)
;;

let normalize_probe_path p =
  let segs =
    String.split_on_char p ~sep:'/' |> List.filter ~f:(fun s -> not (String.is_empty s))
  in
  if List.is_empty segs || List.length segs > 6
  then None
  else if List.for_all segs ~f:is_valid_segment
  then Some (String.concat ~sep:"/" segs)
  else None
;;

let materialize_pattern ~star_repl ~dstar_repl pat =
  let len = String.length pat in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len
    then Buffer.contents buf
    else (
      match pat.[i] with
      | '\\' when i + 1 < len ->
        Buffer.add_char buf pat.[i + 1];
        loop (i + 2)
      | '*' ->
        if i + 1 < len && Char.equal pat.[i + 1] '*'
        then (
          Buffer.add_string buf dstar_repl;
          loop (i + 2))
        else (
          Buffer.add_string buf star_repl;
          loop (i + 1))
      | '?' ->
        Buffer.add_char buf 'q';
        loop (i + 1)
      | '[' ->
        (match String.index_from_opt pat (i + 1) ']' with
         | None ->
           Buffer.add_char buf '[';
           loop (i + 1)
         | Some close ->
           let inner = String.sub pat ~pos:(i + 1) ~len:(close - i - 1) in
           let ch =
             if String.is_empty inner
             then 'a'
             else if Char.equal inner.[0] '!' || Char.equal inner.[0] '^'
             then 'z'
             else if
               String.length inner >= 2
               && Char.equal inner.[0] '['
               && Char.equal inner.[1] ':'
             then '0'
             else if Char.equal inner.[0] '\\' && String.length inner >= 2
             then inner.[1]
             else if Char.equal inner.[0] '/'
             then 'a'
             else inner.[0]
           in
           Buffer.add_char buf ch;
           loop (close + 1))
      | c ->
        Buffer.add_char buf c;
        loop (i + 1))
  in
  loop 0
;;

let synthesize_probes content =
  let candidates = ref standard_ocaml_probes in
  let add p =
    match normalize_probe_path p with
    | None -> ()
    | Some p -> candidates := p :: !candidates
  in
  String.split_on_char content ~sep:'\n'
  |> List.iter ~f:(fun raw ->
    let line = String.trim raw in
    if (not (String.is_empty line)) && not (Char.equal line.[0] '#')
    then (
      let line = Option.value (String.drop_prefix line ~prefix:"!") ~default:line in
      let dir_only, line =
        match String.drop_suffix line ~suffix:"/" with
        | Some s -> true, s
        | None -> false, line
      in
      let line = Option.value (String.drop_prefix line ~prefix:"/") ~default:line in
      if not (String.is_empty line)
      then (
        let p1 = materialize_pattern ~star_repl:"foo" ~dstar_repl:"d1/d2" line in
        let p2 = materialize_pattern ~star_repl:".dot" ~dstar_repl:"" line in
        if dir_only
        then (
          add (p1 ^ "/inside.ml");
          add ("nested/" ^ p1 ^ "/inside.ml");
          add ("file_probe/" ^ p1))
        else (
          add p1;
          add p2;
          add ("nested/" ^ p1);
          add ("dir_probe/" ^ p1 ^ "/inside.ml")))));
  (* Remove file/directory collisions: if a path is an ancestor directory of
     another path, drop the plain file entry with the same name. *)
  let unique = String.Set.of_list !candidates |> String.Set.to_list in
  let dir_prefixes =
    List.fold_left unique ~init:String.Set.empty ~f:(fun acc path ->
      let rec add_ancestors from acc =
        match String.index_from_opt path from '/' with
        | None -> acc
        | Some slash ->
          let anc = String.sub path ~pos:0 ~len:slash in
          add_ancestors (slash + 1) (String.Set.add acc anc)
      in
      add_ancestors 0 acc)
  in
  List.filter unique ~f:(fun p -> not (String.Set.mem dir_prefixes p))
;;

let clean_worktree dir =
  match Sys.readdir (Path.to_string dir) with
  | entries ->
    Array.iter entries ~f:(fun name ->
      if not (String.equal name ".git")
      then Path.rm_rf ~allow_external:true (Path.relative dir name))
;;

let%expect_test "real-world OCaml .gitignore corpus validated against git" =
  let dir = Temp.create Dir ~prefix:"dune_gitignore_corpus" ~suffix:"" in
  let total_repos = ref 0 in
  let total_files = ref 0 in
  let total_ignored = ref 0 in
  let mismatches = ref [] in
  Exn.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    ~f:(fun () ->
      ignore (run_git ~dir [ "init"; "-q" ] : string);
      List.iter Ocaml_corpus.all ~f:(fun (repo, content) ->
        incr total_repos;
        clean_worktree dir;
        let files = synthesize_probes content in
        total_files := !total_files + List.length files;
        write_file (Path.relative dir ".gitignore") content;
        List.iter files ~f:(fun rel_file ->
          let full = Path.relative dir rel_file in
          Path.mkdir_p (Path.parent_exn full);
          write_file full "");
        let git_vis, git_ign = git_status_classify ~dir in
        total_ignored := !total_ignored + List.length git_ign;
        let our_vis, our_ign = our_classify ~gitignores:[ "", content ] ~files in
        let gi = Gitignore.parse content in
        let single_vis, single_ign =
          List.partition files ~f:(fun path ->
            not (Gitignore.is_ignored gi ~path ~is_dir:false))
        in
        let single_vis = List.sort single_vis ~compare:String.compare in
        let single_ign = List.sort single_ign ~compare:String.compare in
        if
          not
            (List.equal String.equal git_vis our_vis
             && List.equal String.equal git_ign our_ign
             && List.equal String.equal git_vis single_vis
             && List.equal String.equal git_ign single_ign)
        then (
          let git_ign_s = String.Set.of_list git_ign in
          let our_ign_s = String.Set.of_list our_ign in
          let only_git = String.Set.diff git_ign_s our_ign_s |> String.Set.to_list in
          let only_our = String.Set.diff our_ign_s git_ign_s |> String.Set.to_list in
          mismatches := (repo, only_git, only_our) :: !mismatches)));
  Printf.printf
    "Validated %d OCaml .gitignore files (%d paths: %d ignored, %d visible): %d mismatches\n"
    !total_repos
    !total_files
    !total_ignored
    (!total_files - !total_ignored)
    (List.length !mismatches);
  List.iter (List.rev !mismatches) ~f:(fun (repo, only_git, only_our) ->
    Printf.printf
      "MISMATCH in %s:\n  git-only ignored: %s\n  our-only ignored: %s\n"
      repo
      (format_list only_git)
      (format_list only_our));
  [%expect
    {| Validated 105 OCaml .gitignore files (20346 paths: 12307 ignored, 8039 visible): 0 mismatches |}]
;;
