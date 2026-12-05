open Import

type t =
  | Data_only
  | Normal
  | Vendored

module Map = struct
  type 'a t =
    { data_only : 'a
    ; vendored : 'a
    ; normal : 'a
    }

  let equal f { data_only; vendored; normal } t =
    f data_only t.data_only && f vendored t.vendored && f normal t.normal
  ;;

  let merge x y ~f =
    { data_only = f x.data_only y.data_only
    ; vendored = f x.vendored y.vendored
    ; normal = f x.normal y.normal
    }
  ;;

  let find { data_only; vendored; normal } = function
    | Data_only -> data_only
    | Vendored -> vendored
    | Normal -> normal
  ;;

  let to_dyn f { data_only; vendored; normal } =
    let open Dyn in
    record [ "data_only", f data_only; "vendored", f vendored; "normal", f normal ]
  ;;

  let init ~f = { data_only = f Data_only; vendored = f Vendored; normal = f Normal }
end

let repr =
  Repr.variant
    "source-dir-status"
    [ Repr.case0 "Data_only" ~test:(function
        | Data_only -> true
        | Normal | Vendored -> false)
    ; Repr.case0 "Vendored" ~test:(function
        | Vendored -> true
        | Data_only | Normal -> false)
    ; Repr.case0 "Normal" ~test:(function
        | Normal -> true
        | Data_only | Vendored -> false)
    ]
;;

let to_dyn = Repr.to_dyn repr

let to_string = function
  | Data_only -> "data_only"
  | Vendored -> "vendored"
  | Normal -> "normal"
;;

module Or_ignored = struct
  type nonrec t =
    | Ignored
    | Status of t
end

module Set = struct
  open Map

  type t = bool Map.t

  let all = { data_only = true; vendored = true; normal = true }
  let normal_only = { data_only = false; vendored = false; normal = true }

  let to_list { data_only; vendored; normal } =
    let acc = [] in
    let acc = if vendored then Vendored :: acc else acc in
    let acc = if data_only then Data_only :: acc else acc in
    let acc = if normal then Normal :: acc else acc in
    acc
  ;;
end

module Per_dir = struct
  type nonrec t = t Filename.Map.t

  let status t ~dir =
    match Filename.Map.find t dir with
    | None -> Or_ignored.Ignored
    | Some s -> Or_ignored.Status s
  ;;
end

module Spec = struct
  type t = Predicate_lang.Glob.t Map.t
  type input = (Loc.t * Predicate_lang.Glob.t) option Map.t

  let standard_dirs = Predicate_lang.Glob.of_glob (Glob.of_string "[!._]*")

  let default : t =
    { Map.normal = Predicate_lang.standard
    ; data_only = Predicate_lang.false_
    ; vendored = Predicate_lang.false_
    }
  ;;

  let create (t : input) =
    Map.init ~f:(fun kind ->
      match Map.find t kind with
      | None -> Map.find default kind
      | Some (_loc, s) -> s)
  ;;

  let eval (t : t) ~gitignore ~dirs : Per_dir.t =
    (* This function defines the unexpected behavior of: (dirs foo)
       (data_only_dirs bar)

       In this setup, bar is actually ignored rather than being data only. Because
       it was excluded from the total set of directories. *)
    Filename.Array.Set.fold dirs ~init:Filename.Map.empty ~f:(fun dir acc ->
      let name = Filename.to_string dir in
      let normal_standard =
        if Gitignore.Stack.is_ignored gitignore ~name ~is_dir:true
        then Predicate_lang.false_
        else standard_dirs
      in
      let statuses =
        { Map.normal = Predicate_lang.Glob.test t.normal ~standard:normal_standard name
        ; data_only =
            Predicate_lang.Glob.test t.data_only ~standard:Predicate_lang.false_ name
        ; vendored =
            Predicate_lang.Glob.test t.vendored ~standard:Predicate_lang.false_ name
        }
        |> Set.to_list
      in
      match statuses with
      | [] -> acc
      | statuses ->
        (* If a directory has a status other than [Normal], then the [Normal]
           status is irrelevant so we just filter it out. *)
        let status =
          match
            List.filter statuses ~f:(function
              | Normal -> false
              | _ -> true)
          with
          | [] -> Normal
          | [ status ] -> status
          | statuses ->
            (* CR-rgrinberg: this error needs a location *)
            User_error.raise
              [ Pp.textf
                  "Directory %s was marked as %s, it can't be marked as %s."
                  (Filename.to_string dir)
                  (String.enumerate_and (List.map statuses ~f:to_string))
                  (match List.length statuses with
                   | 2 -> "both"
                   | _ -> "all these")
              ]
        in
        Filename.Map.set acc dir status)
  ;;
end
