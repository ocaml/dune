open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module Dune_sexp = Stdune.Dune_sexp

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 3_000
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

let pform_equal (a : Dune_sexp.Template.Pform.t) (b : Dune_sexp.Template.Pform.t) =
  String.equal a.name b.name
  && Option.equal
       (fun x y ->
          String.equal
            (Dune_sexp.Template.Pform.Payload.to_string x)
            (Dune_sexp.Template.Pform.Payload.to_string y))
       a.payload
       b.payload
;;

let template_part_equal a b =
  match a, b with
  | Dune_sexp.Template.Part.Text s1, Dune_sexp.Template.Part.Text s2 -> String.equal s1 s2
  | Pform p1, Pform p2 -> pform_equal p1 p2
  | _ -> false
;;

let rec dune_sexp_equal (a : Dune_sexp.t) (b : Dune_sexp.t) =
  match a, b with
  | Atom x, Atom y ->
    String.equal (Dune_sexp.Atom.to_string x) (Dune_sexp.Atom.to_string y)
  | Quoted_string x, Quoted_string y -> String.equal x y
  | List xs, List ys -> List.equal dune_sexp_equal xs ys
  | Template tx, Template ty ->
    Bool.equal tx.quoted ty.quoted && List.equal template_part_equal tx.parts ty.parts
  | _ -> false
;;

module Sexp_ast = struct
  type t = Dune_sexp.t

  let sexp_of_t t = Sexp.Atom (Dyn.to_string (Dune_sexp.to_dyn t))

  let gen_atom_string =
    let gen_char =
      Gen.of_list
        [ 'a'; 'b'; 'z'; 'A'; '0'; '9'; '_'; '-'; '.'; '/'; ':'; '+'; '='; '%'; '{'; '}' ]
    in
    let* len = Gen.int_uniform_inclusive 1 12 in
    let+ chars = Gen.list_with_length ~length:len gen_char in
    let s = String.of_char_list chars in
    if Dune_sexp.Atom.is_valid s && not (String.is_substring s ~substring:"%{")
    then s
    else "atom"
  ;;

  let gen_quoted_string =
    let gen_piece =
      Gen.weighted_union
        [ 3.0, Gen.map Gen.char_print ~f:String.of_char
        ; ( 3.0
          , Gen.of_list
              [ "\""
              ; "\\"
              ; "%"
              ; "{"
              ; "}"
              ; "\n"
              ; "\r"
              ; "\t"
              ; "\b"
              ; "\000"
              ; "\127"
              ; "\128"
              ; "\255"
              ; " "
              ; ";"
              ; "("
              ; ")"
              ; "\xc3\xa9"
              ; "\xe2\x98\x83"
              ; "\xf0\x9f\x98\x80"
              ] )
        ]
    in
    let* len = Gen.int_uniform_inclusive 0 16 in
    Gen.list_with_length ~length:len gen_piece |> Gen.map ~f:(String.concat ~sep:"")
  ;;

  let gen_pform =
    let* name = Gen.of_list [ "var"; "foo-bar"; "a_b"; "dep"; "read"; "x1" ] in
    let+ payload = Gen.option (Gen.of_list [ "foo.ml"; "a:b"; "path/to/file"; "x" ]) in
    { Dune_sexp.Template.Pform.loc = Stdune.Loc.none
    ; name
    ; payload = Option.map payload ~f:Dune_sexp.Template.Pform.Payload.of_string
    }
  ;;

  let gen_template =
    let* quoted = Gen.bool in
    let gen_text =
      let gen_s = if quoted then gen_quoted_string else gen_atom_string in
      let+ s = gen_s in
      if String.is_empty s
      then None
      else if (not quoted) && String.is_substring s ~substring:"%{"
      then None
      else Some (Dune_sexp.Template.Part.Text s)
    in
    let* n_pforms = Gen.int_uniform_inclusive 1 3 in
    let* pforms = Gen.list_with_length ~length:n_pforms gen_pform in
    let* texts = Gen.list_with_length ~length:(n_pforms + 1) (Gen.option gen_text) in
    let rec interleave ts ps =
      match ts, ps with
      | t :: ts, p :: ps ->
        let t_part =
          match t with
          | Some (Some part) -> [ part ]
          | _ -> []
        in
        t_part @ (Dune_sexp.Template.Part.Pform p :: interleave ts ps)
      | [ Some (Some part) ], [] -> [ part ]
      | _ -> []
    in
    (* Merge adjacent Text parts just like the parser does *)
    let rec merge_texts = function
      | Dune_sexp.Template.Part.Text a :: Text b :: rest ->
        merge_texts (Text (a ^ b) :: rest)
      | x :: rest -> x :: merge_texts rest
      | [] -> []
    in
    let parts = merge_texts (interleave texts pforms) in
    Gen.return { Dune_sexp.Template.quoted; parts; loc = Stdune.Loc.none }
  ;;

  let rec gen_sexp depth =
    let leaves =
      [ ( 3.0
        , Gen.map gen_atom_string ~f:(fun s ->
            Dune_sexp.Atom (Dune_sexp.Atom.of_string s)) )
      ; 3.0, Gen.map gen_quoted_string ~f:(fun s -> Dune_sexp.Quoted_string s)
      ; 2.5, Gen.map gen_template ~f:(fun t -> Dune_sexp.Template t)
      ]
    in
    if depth = 0
    then Gen.weighted_union leaves
    else
      Gen.weighted_union
        (leaves
         @ [ ( 3.0
             , let* n = Gen.int_uniform_inclusive 0 4 in
               Gen.list_with_length ~length:n (gen_sexp (depth - 1))
               |> Gen.map ~f:(fun l -> Dune_sexp.List l) )
           ])
  ;;

  let quickcheck_generator = gen_sexp 2

  let rec shrink_sexp (s : Dune_sexp.t) : Dune_sexp.t Sequence.t =
    match s with
    | Atom a ->
      let str = Dune_sexp.Atom.to_string a in
      Shrink.shrink quickcheck_shrinker_string str
      |> Sequence.filter ~f:(fun x ->
        (not (String.is_empty x))
        && Dune_sexp.Atom.is_valid x
        && not (String.is_substring x ~substring:"%{"))
      |> Sequence.map ~f:(fun x -> Dune_sexp.Atom (Dune_sexp.Atom.of_string x))
    | Quoted_string str ->
      Shrink.shrink quickcheck_shrinker_string str
      |> Sequence.map ~f:(fun x -> Dune_sexp.Quoted_string x)
    | List xs ->
      let sub_elems = Sequence.of_list xs in
      let shorter =
        Shrink.shrink (quickcheck_shrinker_list (Shrink.create shrink_sexp)) xs
        |> Sequence.map ~f:(fun ys -> Dune_sexp.List ys)
      in
      Sequence.append sub_elems shorter
    | Template t ->
      let drop_texts =
        let only_pforms =
          List.filter t.parts ~f:(function
            | Dune_sexp.Template.Part.Pform _ -> true
            | Text _ -> false)
        in
        if List.length only_pforms < List.length t.parts
        then Sequence.singleton (Dune_sexp.Template { t with parts = only_pforms })
        else Sequence.empty
      in
      let drop_pform =
        match
          List.filter t.parts ~f:(function
            | Dune_sexp.Template.Part.Pform _ -> true
            | Text _ -> false)
        with
        | p :: _ :: _ -> Sequence.singleton (Dune_sexp.Template { t with parts = [ p ] })
        | _ -> Sequence.empty
      in
      Sequence.append drop_texts drop_pform
  ;;

  let quickcheck_shrinker = Shrink.create shrink_sexp
end

let%quick_test
    ("Dune_sexp.to_string and Parser.parse_string round trip" [@config quick_test_config])
  =
  fun (sexp : Sexp_ast.t) ->
  let printed = Dune_sexp.to_string sexp in
  let ast = Dune_sexp.Parser.parse_string ~fname:"test" ~mode:Single printed in
  let reparsed = Dune_sexp.Ast.remove_locs ast in
  assert (dune_sexp_equal sexp reparsed)
;;

module Noisy_sexp = struct
  type t = string [@@deriving sexp_of]

  let gen_chunk =
    Gen.weighted_union
      [ ( 5.0
        , Gen.of_list
            [ "("
            ; ")"
            ; "\""
            ; "\"\\| "
            ; "\"\\> "
            ; "\\n"
            ; "\\r"
            ; "\\t"
            ; "\\b"
            ; "\\%"
            ; "\\\\"
            ; "\\\""
            ; "\\065"
            ; "\\999"
            ; "\\x41"
            ; "\\xZZ"
            ; "\\z"
            ; "\\\n  "
            ; "%{"
            ; "%{foo}"
            ; "%{foo:bar}"
            ; "%{foo:}"
            ; "%{}"
            ; "%"
            ; ";"
            ; "; comment\n"
            ; "abc"
            ; " "
            ; "\n"
            ; "\r\n"
            ; "\128"
            ] )
      ; 1.0, Gen.string
      ]
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 12 in
    Gen.list_with_length ~length:n gen_chunk |> Gen.map ~f:(String.concat ~sep:"")
  ;;

  let quickcheck_shrinker = quickcheck_shrinker_string
end

let%quick_test
    ("Dune_sexp.Parser.parse_string Many/Cst consistency and no state leak"
     [@config quick_test_config])
  =
  fun (noisy : Noisy_sexp.t) ->
  let many_res =
    match Dune_sexp.Parser.parse_string ~fname:"noisy" ~mode:Many noisy with
    | asts -> Ok (List.map asts ~f:Dune_sexp.Ast.remove_locs)
    | exception Stdune.User_error.E _ -> Error ()
  in
  let cst_res =
    match Dune_sexp.Parser.parse_string ~fname:"noisy" ~mode:Cst noisy with
    | csts ->
      Ok
        (List.filter_map csts ~f:Dune_sexp.Cst.abstract
         |> List.map ~f:Dune_sexp.Ast.remove_locs)
    | exception Stdune.User_error.E _ -> Error ()
  in
  (match many_res, cst_res with
   | Ok xs, Ok ys -> assert (List.equal dune_sexp_equal xs ys)
   | Error (), Error () -> ()
   | _ -> assert false);
  (* Subsequent clean parses (quoted, template, block string) must never be corrupted *)
  let clean_quoted =
    Dune_sexp.Parser.parse_string ~fname:"clean" ~mode:Single {|"clean"|}
    |> Dune_sexp.Ast.remove_locs
  in
  assert (dune_sexp_equal clean_quoted (Quoted_string "clean"));
  let clean_tmpl =
    Dune_sexp.Parser.parse_string ~fname:"clean" ~mode:Single {|"hello %{world}"|}
    |> Dune_sexp.Ast.remove_locs
  in
  assert (
    dune_sexp_equal
      clean_tmpl
      (Template
         { quoted = true
         ; loc = Stdune.Loc.none
         ; parts =
             [ Text "hello "
             ; Pform { loc = Stdune.Loc.none; name = "world"; payload = None }
             ]
         }));
  let clean_block =
    Dune_sexp.Parser.parse_string ~fname:"clean" ~mode:Single "\"\\| hello"
    |> Dune_sexp.Ast.remove_locs
  in
  assert (dune_sexp_equal clean_block (Quoted_string "hello"))
;;

module Escape_input = struct
  type t = string [@@deriving sexp_of]

  let gen_piece =
    Gen.weighted_union
      [ 3.0, Gen.map (Gen.char_uniform_inclusive '\000' '\031') ~f:String.of_char
      ; ( 3.0
        , Gen.of_list
            [ "\000"
            ; "\001"
            ; "\031"
            ; "\127"
            ; "\""
            ; "\\"
            ; "%"
            ; "{"
            ; "%{"
            ; "\n"
            ; "\r"
            ; "\t"
            ; "\b"
            ; "a"
            ; " "
            ; "~"
            ; "\xc3\xa9"
            ; "\xe2\x82\xac"
            ; "\xf0\x9d\x84\x9e"
            ; "\xc3"
            ; "\xe2\x82"
            ; "\xf0\x9d\x84"
            ; "\x80"
            ; "\xff"
            ] )
      ; 1.0, Gen.map (Gen.char_uniform_inclusive '\000' '\255') ~f:String.of_char
      ]
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 24 in
    Gen.list_with_length ~length:n gen_piece |> Gen.map ~f:(String.concat ~sep:"")
  ;;

  let quickcheck_shrinker = quickcheck_shrinker_string
end

let ref_escape s =
  let buf = Buffer.create (String.length s) in
  let len = String.length s in
  let rec loop i =
    if i >= len
    then Buffer.contents buf
    else (
      match String.get s i with
      | ('\"' | '\\') as c ->
        Buffer.add_char buf '\\';
        Buffer.add_char buf c;
        loop (i + 1)
      | '\n' ->
        Buffer.add_string buf "\\n";
        loop (i + 1)
      | '\t' ->
        Buffer.add_string buf "\\t";
        loop (i + 1)
      | '\r' ->
        Buffer.add_string buf "\\r";
        loop (i + 1)
      | '\b' ->
        Buffer.add_string buf "\\b";
        loop (i + 1)
      | '%' when i + 1 < len && Char.equal (String.get s (i + 1)) '{' ->
        Buffer.add_string buf "\\%";
        loop (i + 1)
      | ' ' .. '~' as c ->
        Buffer.add_char buf c;
        loop (i + 1)
      | c ->
        let code = Char.to_int c in
        let decode = Stdlib.String.get_utf_8_uchar s i in
        let ulen = Stdlib.Uchar.utf_decode_length decode in
        if code >= 128 && Stdlib.Uchar.utf_decode_is_valid decode && ulen > 1
        then (
          Buffer.add_substring buf s ~pos:i ~len:ulen;
          loop (i + ulen))
        else (
          Printf.bprintf buf "\\%03d" code;
          loop (i + 1)))
  in
  loop 0
;;

let%quick_test
    ("Dune_sexp.Escape.quoted and Template.to_string match reference escaper and never \
      emit raw control bytes"
     [@config quick_test_config])
  =
  fun (s : Escape_input.t) ->
  let expected = "\"" ^ ref_escape s ^ "\"" in
  let quoted = Dune_sexp.to_string (Quoted_string s) in
  assert (String.equal quoted expected);
  let tmpl_quoted =
    Dune_sexp.Template.to_string
      { quoted = true; loc = Stdune.Loc.none; parts = [ Text s ] }
  in
  assert (String.equal tmpl_quoted expected);
  String.iter quoted ~f:(fun c ->
    let code = Char.to_int c in
    assert (not (code < 32 || code = 127)));
  let parsed =
    Dune_sexp.Parser.parse_string ~fname:"escape" ~mode:Single quoted
    |> Dune_sexp.Ast.remove_locs
  in
  assert (dune_sexp_equal parsed (Quoted_string s))
;;
