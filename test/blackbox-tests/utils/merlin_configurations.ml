open Stdune
module Context_name = Dune_engine.Context_name
module Merlin_db = Dune_rules.Merlin_db
module Processed = Dune_rules.Merlin.Processed

let rec sexp_to_json = function
  | Sexp.Atom atom -> Json.string atom
  | Sexp.List items -> Json.list (List.map items ~f:sexp_to_json)
;;

let print ~json file { Processed.mode; is_default; kind; counterpart; directives } =
  let mode =
    match mode with
    | Dune_lang.Compilation_mode.Ocaml -> "ocaml"
    | Melange -> "melange"
  in
  let kind = Ocaml.Ml_kind.to_string kind in
  let counterpart = Option.map counterpart ~f:Path.to_string in
  if json
  then
    Json.assoc
      [ "file", Json.string file
      ; "mode", Json.string mode
      ; "is_default", Json.bool is_default
      ; "kind", Json.string kind
      ; ( "counterpart"
        , Option.map counterpart ~f:Json.string |> Option.value ~default:`Null )
      ; "directives", sexp_to_json directives
      ]
    |> Json.to_string
    |> print_endline
  else
    Printf.printf
      "%s: %s %b %s %s\n"
      file
      mode
      is_default
      kind
      (Option.value counterpart ~default:"-")
;;

let print_configurations ~json config ~context files =
  let ctx_dir = Context_name.build_dir context in
  List.iter files ~f:(fun file ->
    let path = Path.Build.relative ctx_dir file in
    match Processed.configurations config ~file:path with
    | None -> if not json then Printf.printf "%s: none\n" file
    | Some configurations -> Nonempty_list.iter configurations ~f:(print ~json file))
;;

let () =
  Path.set_root (Path.External.cwd ());
  Path.Build.set_build_dir (Path.Outside_build_dir.of_string "_build");
  match List.tl (Array.to_list Sys.argv) with
  | [ "--db-stats" ] ->
    (match Merlin_db.open_ro ~dir:(Merlin_db.default_dir ()) with
     | Ok None -> print_endline "none"
     | Error msg -> failwith msg
     | Ok (Some ro) ->
       Fun.protect
         ~finally:(fun () -> Merlin_db.close_ro ro)
         (fun () ->
            print_endline (Dyn.to_string (Merlin_db.Stats.to_dyn (Merlin_db.stats ro)))))
  | "--db" :: rest ->
    let json, rest =
      match rest with
      | "--json" :: rest -> true, rest
      | rest -> false, rest
    in
    (match rest with
     | ctx :: dir :: ident :: (_ :: _ as files) ->
       let context = Context_name.of_string ctx in
       (match Merlin_db.open_ro ~dir:(Merlin_db.default_dir ()) with
        | Ok None -> failwith "merlin db does not exist"
        | Error msg -> failwith msg
        | Ok (Some ro) ->
          Fun.protect
            ~finally:(fun () -> Merlin_db.close_ro ro)
            (fun () ->
               match
                 Merlin_db.read_stanza
                   ro
                   ~ctx:context
                   ~dir:(Path.Source.of_string dir)
                   ~ident
               with
               | Error msg -> failwith msg
               | Ok None -> failwith "stanza not found in merlin db"
               | Ok (Some resolved) ->
                 let config = Processed.of_db_entry resolved in
                 print_configurations ~json config ~context files))
     | _ ->
       failwith "usage: merlin_configurations --db [--json] CONTEXT DIR IDENT FILE...")
  | args ->
    let json, args =
      match args with
      | "--json" :: args -> true, args
      | args -> false, args
    in
    (match args with
     | config :: (_ :: _ as files) ->
       let config =
         match Processed.load_file (Path.of_string config) with
         | Ok config -> config
         | Error message -> failwith message
       in
       print_configurations ~json config ~context:Context_name.default files
     | _ -> failwith "usage: merlin_configurations [--json] CONFIG FILE...")
;;
