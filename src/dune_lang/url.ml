open Import

module T = struct
  type nonrec t = OpamUrl.t

  let backend_repr =
    Repr.variant
      "opam-url-backend"
      [ Repr.case0 "http" ~test:(function
          | `http -> true
          | _ -> false)
      ; Repr.case0 "rsync" ~test:(function
          | `rsync -> true
          | _ -> false)
      ; Repr.case0 "git" ~test:(function
          | `git -> true
          | _ -> false)
      ; Repr.case0 "hg" ~test:(function
          | `hg -> true
          | _ -> false)
      ; Repr.case0 "darcs" ~test:(function
          | `darcs -> true
          | _ -> false)
      ]
  ;;

  let repr =
    Repr.record
      "opam-url"
      [ Repr.field "transport" Repr.string ~get:(fun (t : OpamUrl.t) -> t.transport)
      ; Repr.field "path" Repr.string ~get:(fun (t : OpamUrl.t) -> t.path)
      ; Repr.field "hash" (Repr.option Repr.string) ~get:(fun (t : OpamUrl.t) -> t.hash)
      ; Repr.field "backend" backend_repr ~get:(fun (t : OpamUrl.t) -> t.backend)
      ]
  ;;

  let to_dyn t = Dyn.string (OpamUrl.to_string t)
  let compare x y = Ordering.of_int (OpamUrl.compare x y)
end

include T

include (
  Repr.Poly
    (T) :
    sig
      val equal : t -> t -> bool
      val hash : t -> int
    end)

let decode_loc =
  let open Dune_sexp.Decoder in
  map_validate (located string) ~f:(fun (loc, s) ->
    match OpamUrl.of_string s with
    | url -> Ok (loc, url)
    | exception OpamUrl.Parse_error m ->
      Error (User_message.make [ Pp.text "invalid url "; Pp.text m ]))
;;

let to_string = OpamUrl.to_string
