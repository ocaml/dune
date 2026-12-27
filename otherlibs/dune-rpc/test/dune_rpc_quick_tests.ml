open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module Where = Dune_rpc.Private.Where
module Glob = Dune_rpc.Private.Glob

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 3_000
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

(* === Where === *)

module Where_case = struct
  type t = Where.t

  let sexp_of_t w = Sexp.Atom (Dyn.to_string (Where.to_dyn w))

  let gen_str =
    let gen_char =
      Gen.weighted_union
        [ 3.0, Gen.char_alphanum
        ; ( 3.0
          , Gen.of_list
              [ '/'
              ; '.'
              ; '-'
              ; '_'
              ; '\\'
              ; ' '
              ; ':'
              ; ','
              ; '='
              ; '%'
              ; ';'
              ; '\n'
              ; '\000'
              ; '\128'
              ; '\200'
              ; '\255'
              ] )
        ]
    in
    let* len = Gen.int_uniform_inclusive 0 24 in
    Gen.list_with_length ~length:len gen_char |> Gen.map ~f:String.of_char_list
  ;;

  let quickcheck_generator =
    Gen.weighted_union
      [ 2.0, Gen.map gen_str ~f:(fun p -> `Unix p)
      ; ( 2.0
        , let* host = gen_str in
          let+ port = Gen.int_uniform_inclusive 0 65535 in
          `Ip (`Host host, `Port port) )
      ]
  ;;

  let quickcheck_shrinker =
    Shrink.create (function
      | `Unix p ->
        Shrink.shrink quickcheck_shrinker_string p |> Sequence.map ~f:(fun p' -> `Unix p')
      | `Ip (`Host h, `Port port) ->
        let by_h =
          Shrink.shrink quickcheck_shrinker_string h
          |> Sequence.map ~f:(fun h' -> `Ip (`Host h', `Port port))
        in
        let by_p =
          Shrink.shrink quickcheck_shrinker_int port
          |> Sequence.filter ~f:(fun p' -> p' >= 0 && p' <= 65535)
          |> Sequence.map ~f:(fun p' -> `Ip (`Host h, `Port p'))
        in
        Sequence.append by_h by_p)
  ;;
end

let%quick_test
    ("Where round trips through env (D-Bus) and to_string" [@config quick_test_config])
  =
  fun (w : Where_case.t) ->
  let env = Where.add_to_env w Stdune.Env.empty in
  (match Where.of_env env with
   | Ok w' -> assert (Stdune.Ordering.is_eq (Where.compare w w'))
   | Error _ -> assert false);
  let s = Where.to_string w in
  let env2 = Stdune.Env.add Stdune.Env.empty ~var:Where.env_var ~value:s in
  match Where.of_env env2 with
  | Ok w' -> assert (Stdune.Ordering.is_eq (Where.compare w w'))
  | Error _ -> assert false
;;

module Noisy_dbus = struct
  type t = string [@@deriving sexp_of]

  let gen_chunk =
    Gen.weighted_union
      [ ( 4.0
        , Gen.of_list
            [ "unix:"
            ; "tcp:"
            ; "path="
            ; "host="
            ; "port="
            ; "0"
            ; "8080"
            ; "99999999999999999999999"
            ; ","
            ; ":"
            ; ";"
            ; "="
            ; "%"
            ; "%20"
            ; "%zz"
            ; "%0"
            ; "foo"
            ; "/tmp/a"
            ] )
      ; 2.0, Gen.string
      ]
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 10 in
    Gen.list_with_length ~length:n gen_chunk
    |> Gen.map ~f:(fun parts ->
      String.concat ~sep:"" parts |> String.filter ~f:(fun c -> not (Char.equal c '\000')))
  ;;

  let quickcheck_shrinker = quickcheck_shrinker_string
end

let%quick_test
    ("Where.of_env handles noisy D-Bus addresses and round-trips Ok"
     [@config quick_test_config])
  =
  fun (s : Noisy_dbus.t) ->
  let env = Stdune.Env.add Stdune.Env.empty ~var:Where.env_var ~value:s in
  match Where.of_env env with
  | Ok w ->
    let env2 = Where.add_to_env w Stdune.Env.empty in
    (match Where.of_env env2 with
     | Ok w2 -> assert (Stdune.Ordering.is_eq (Where.compare w w2))
     | Error _ -> assert false)
  | Error (`Exn (Where.E _)) | Error `Missing -> ()
  | Error (`Exn exn) -> raise exn
;;

(* === Glob (consolidated suite — Dune_lang.Glob re-exports Dune_rpc.Private.Glob) === *)

module Rpc_glob_case = struct
  type atom =
    | Lit of char
    | Star
    | Double_star
    | Qmark
    | Group of string list
    | Char_set of bool * string
  [@@deriving sexp_of]

  type t =
    { leading : [ `None | `Star | `Double_star ]
    ; atoms : atom list
    ; samples : string list
    }
  [@@deriving sexp_of]

  let gen_plain_ch = Gen.of_list [ 'a'; 'b'; 'c'; '.'; '/'; '-' ]

  let gen_lit_ch =
    Gen.weighted_union
      [ 4.0, gen_plain_ch; 2.0, Gen.of_list [ '*'; '?'; '{'; '}'; ','; '['; ']'; '\\' ] ]
  ;;

  let gen_atom =
    Gen.weighted_union
      [ 4.0, Gen.map gen_lit_ch ~f:(fun c -> Lit c)
      ; 2.0, Gen.return Star
      ; 1.0, Gen.return Double_star
      ; 2.0, Gen.return Qmark
      ; ( 1.5
        , let* n = Gen.int_uniform_inclusive 1 3 in
          let+ alts =
            Gen.list_with_length
              ~length:n
              (let* len = Gen.int_uniform_inclusive 0 3 in
               Gen.list_with_length ~length:len gen_lit_ch
               |> Gen.map ~f:String.of_char_list)
          in
          Group alts )
      ; ( 1.0
        , let* neg = Gen.bool in
          let* len = Gen.int_uniform_inclusive 1 3 in
          let+ cs = Gen.list_with_length ~length:len gen_plain_ch in
          Char_set (neg, String.of_char_list cs) )
      ]
  ;;

  let gen_matching ~leading ~atoms =
    let gen_no_slash ~min_len ~max_len =
      let* len = Gen.int_uniform_inclusive min_len max_len in
      Gen.list_with_length ~length:len (Gen.of_list [ 'a'; 'b'; '.'; '-'; '*' ])
      |> Gen.map ~f:String.of_char_list
    in
    let gen_lead =
      match leading with
      | `None -> Gen.return ""
      | `Star ->
        let* first = Gen.of_list [ 'a'; 'b'; '-' ] in
        let+ rest = gen_no_slash ~min_len:0 ~max_len:3 in
        String.of_char first ^ rest
      | `Double_star ->
        let* len = Gen.int_uniform_inclusive 0 4 in
        Gen.list_with_length ~length:len gen_plain_ch |> Gen.map ~f:String.of_char_list
    in
    let gen_atom_match = function
      | Lit c -> Gen.return (String.of_char c)
      | Star -> gen_no_slash ~min_len:0 ~max_len:3
      | Double_star ->
        let* first = Gen.of_list [ 'a'; 'b'; '-' ] in
        let+ rest = gen_no_slash ~min_len:0 ~max_len:2 in
        String.of_char first ^ rest
      | Qmark -> Gen.of_list [ "a"; "b"; "."; "-" ]
      | Group [] -> Gen.return ""
      | Group alts -> Gen.of_list alts
      | Char_set (false, cs) ->
        Gen.of_list (String.to_list cs) |> Gen.map ~f:String.of_char
      | Char_set (true, cs) ->
        let allowed =
          List.filter [ 'a'; 'b'; 'c'; '.'; '/'; '-'; 'x' ] ~f:(fun c ->
            not (String.contains cs c))
        in
        (match allowed with
         | [] -> Gen.return "z"
         | _ -> Gen.of_list allowed |> Gen.map ~f:String.of_char)
    in
    let* p0 = gen_lead in
    let+ ps = Gen.all (List.map atoms ~f:gen_atom_match) in
    String.concat (p0 :: ps)
  ;;

  let quickcheck_generator =
    let* leading = Gen.of_list [ `None; `Star; `Double_star ] in
    let* n = Gen.int_uniform_inclusive 0 5 in
    let* atoms = Gen.list_with_length ~length:n gen_atom in
    (* Prevent leading `None followed by Star/Double_star from becoming initial rule *)
    let atoms =
      match leading, atoms with
      | `None, (Star | Double_star) :: _ -> Lit 'a' :: atoms
      | _ -> atoms
    in
    (* Prevent adjacent Star / Double_star from merging into ** in printed text *)
    let rec separate_stars prev_star = function
      | [] -> []
      | (Star | Double_star) :: rest when prev_star -> separate_stars true rest
      | ((Star | Double_star) as s) :: rest -> s :: separate_stars true rest
      | x :: rest -> x :: separate_stars false rest
    in
    let init_star =
      match leading with
      | `Star | `Double_star -> true
      | `None -> false
    in
    let atoms = separate_stars init_star atoms in
    let* pos_samples = Gen.list_with_length ~length:3 (gen_matching ~leading ~atoms) in
    let+ rand_samples =
      Gen.list_with_length
        ~length:4
        (let* len = Gen.int_uniform_inclusive 0 8 in
         Gen.list_with_length ~length:len gen_lit_ch |> Gen.map ~f:String.of_char_list)
    in
    { leading; atoms; samples = pos_samples @ rand_samples }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { leading; atoms; samples } ->
      let by_samples =
        Shrink.shrink (quickcheck_shrinker_list quickcheck_shrinker_string) samples
        |> Sequence.map ~f:(fun s -> { leading; atoms; samples = s })
      in
      let by_atoms =
        Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) atoms
        |> Sequence.filter ~f:(fun a ->
          match leading, a with
          | `None, (Star | Double_star) :: _ -> false
          | _ -> true)
        |> Sequence.map ~f:(fun a -> { leading; atoms = a; samples })
      in
      Sequence.append by_atoms by_samples)
  ;;
end

let pattern_of_case { Rpc_glob_case.leading; atoms; samples = _ } =
  let buf = Buffer.create 16 in
  (match leading with
   | `None -> ()
   | `Star -> Buffer.add_char buf '*'
   | `Double_star -> Buffer.add_string buf "**");
  let add_lit c =
    match c with
    | '*' | '?' | '{' | '}' | ',' | '[' | ']' | '\\' ->
      Buffer.add_char buf '\\';
      Buffer.add_char buf c
    | c -> Buffer.add_char buf c
  in
  List.iter atoms ~f:(function
    | Rpc_glob_case.Lit c -> add_lit c
    | Star -> Buffer.add_char buf '*'
    | Double_star -> Buffer.add_string buf "**"
    | Qmark -> Buffer.add_char buf '?'
    | Group alts ->
      Buffer.add_char buf '{';
      List.iteri alts ~f:(fun i s ->
        if i > 0 then Buffer.add_char buf ',';
        String.iter s ~f:add_lit);
      Buffer.add_char buf '}'
    | Char_set (neg, cs) ->
      Buffer.add_char buf '[';
      if neg then Buffer.add_char buf '!';
      Buffer.add_string buf cs;
      Buffer.add_char buf ']');
  Buffer.contents buf
;;

let ref_match { Rpc_glob_case.leading; atoms; samples = _ } s =
  let len = String.length s in
  let rec go_atoms idx = function
    | [] -> Int.equal idx len
    | Rpc_glob_case.Lit c :: rest ->
      idx < len && Char.equal s.[idx] c && go_atoms (idx + 1) rest
    | Qmark :: rest ->
      idx < len && (not (Char.equal s.[idx] '/')) && go_atoms (idx + 1) rest
    | Star :: rest ->
      let rec try_k k =
        if go_atoms k rest
        then true
        else if k < len && not (Char.equal s.[k] '/')
        then try_k (k + 1)
        else false
      in
      try_k idx
    | Double_star :: rest ->
      (* Non-leading ** matches no_slash_no_dot followed by rep no_slash *)
      if idx >= len || Char.equal s.[idx] '.' || Char.equal s.[idx] '/'
      then false
      else (
        let rec try_k k =
          if go_atoms k rest
          then true
          else if k < len && not (Char.equal s.[k] '/')
          then try_k (k + 1)
          else false
        in
        try_k (idx + 1))
    | Group alts :: rest ->
      List.exists alts ~f:(fun alt ->
        let alen = String.length alt in
        idx + alen <= len
        && String.equal (String.sub s ~pos:idx ~len:alen) alt
        && go_atoms (idx + alen) rest)
    | Char_set (neg, cs) :: rest ->
      idx < len
      &&
      let in_set = String.contains cs s.[idx] in
      (if neg then not in_set else in_set) && go_atoms (idx + 1) rest
  in
  match leading with
  | `None -> go_atoms 0 atoms
  | `Double_star ->
    let rec try_k k =
      if go_atoms k atoms then true else if k < len then try_k (k + 1) else false
    in
    try_k 0
  | `Star ->
    if len = 0 || Char.equal s.[0] '.' || Char.equal s.[0] '/'
    then false
    else (
      let rec try_k k =
        if go_atoms k atoms
        then true
        else if k < len && not (Char.equal s.[k] '/')
        then try_k (k + 1)
        else false
      in
      try_k 1)
;;

let%quick_test ("Dune_rpc.Glob matches reference semantics" [@config quick_test_config]) =
  fun (case : Rpc_glob_case.t) ->
  let pat = pattern_of_case case in
  let g = Glob.of_string pat in
  assert (Stdune.Ordering.is_eq (Glob.compare g (Glob.of_string pat)));
  List.iter case.samples ~f:(fun s ->
    assert (Bool.equal (Glob.test g s) (ref_match case s)))
;;

module Ext_glob_case = struct
  type t =
    { exts : string list
    ; name : string
    }
  [@@deriving sexp_of]

  let all_exts = [ ".ml"; ".mli"; ".c"; ".h"; ".txt"; ".exe"; ".cmo"; ".a" ]

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 1 5 in
    let* exts = Gen.list_with_length ~length:n (Gen.of_list all_exts) in
    let* stem = Gen.of_list [ ""; "foo"; "bar.baz"; "a"; "x.ml"; ".dot"; "a/b" ] in
    let+ ext_suffix =
      Gen.weighted_union [ 3.0, Gen.of_list all_exts; 2.0, Gen.return "" ]
    in
    { exts; name = stem ^ ext_suffix }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { exts; name } ->
      let by_exts =
        Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) exts
        |> Sequence.filter ~f:(fun xs -> not (List.is_empty xs))
        |> Sequence.map ~f:(fun xs -> { exts = xs; name })
      in
      let by_name =
        Shrink.shrink quickcheck_shrinker_string name
        |> Sequence.map ~f:(fun s -> { exts; name = s })
      in
      Sequence.append by_exts by_name)
  ;;
end

let%quick_test
    ("Glob.matching_extensions matches suffix membership" [@config quick_test_config])
  =
  fun ({ exts; name } : Ext_glob_case.t) ->
  let fexts = List.map exts ~f:Stdune.Filename.Extension.of_string_exn in
  let g = Glob.matching_extensions fexts in
  let expected =
    String.length name > 0
    && (not (Char.equal (String.get name 0) '.'))
    && (not (String.contains name '/'))
    && List.exists exts ~f:(fun suffix ->
      String.length name > String.length suffix && String.is_suffix name ~suffix)
  in
  assert (Bool.equal (Glob.test g name) expected)
;;

module Noisy_glob = struct
  type t = string [@@deriving sexp_of]

  let gen_tok =
    Gen.weighted_union
      [ ( 5.0
        , Gen.of_list
            [ "*"
            ; "**"
            ; "***"
            ; "?"
            ; "{"
            ; "}"
            ; ","
            ; "["
            ; "[!"
            ; "]"
            ; "\\"
            ; "\\*"
            ; "\\{"
            ; "a"
            ; "."
            ; "/"
            ] )
      ; 1.0, Gen.string
      ]
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 12 in
    Gen.list_with_length ~length:n gen_tok |> Gen.map ~f:(String.concat ~sep:"")
  ;;

  let quickcheck_shrinker = quickcheck_shrinker_string
end

let%quick_test
    ("Dune_rpc.Glob.of_string_result never crashes on glob token soup"
     [@config quick_test_config])
  =
  fun (s : Noisy_glob.t) ->
  match Glob.of_string_result s with
  | Ok g -> ignore (Glob.test g s : bool)
  | Error (pos, _) -> assert (pos >= 0 && pos <= String.length s)
;;
