module Float = Stdlib.Float

(* Mini clone of Dune_lang.Decoder. Main advantage is that it forbids all the
   crazy stuff and is automatically bi-directional *)

(* TODO error handling is complete crap for now.

   This should be unified with [Dune_lang.Decoder] eventually. *)

type error =
  | Parse_error of
      { message : string
      ; payload : (string * Sexp.t) list
      }

let dyn_of_error =
  let open Dyn in
  function
  | Parse_error { message; payload } ->
    record
      [ "message", string message; "payload", list (pair string Sexp.to_dyn) payload ]
;;

exception Of_sexp of error

let raise_of_sexp ?(payload = []) message =
  raise (Of_sexp (Parse_error { message; payload }))
;;

let () =
  Printexc.register_printer (function
    | Of_sexp (Parse_error { message; payload }) ->
      Some (message ^ " " ^ Sexp.to_string (Sexp.record payload))
    | _ -> None)
;;

let compare_field (a : Sexp.t) (b : Sexp.t) =
  match a, b with
  | List (Atom a :: _), List (Atom b :: _) -> Stdlib.String.compare a b
  | _ -> Code_error.raise "Conv: malformed field entry" []
;;

module Fields = struct
  type t =
    | Small of Sexp.t list
    | Large of Sexp.t String.Map.t

  let small_limit = 16

  let check_empty = function
    | Small [] -> ()
    | Small xs ->
      let sorted = Stdlib.List.sort compare_field xs in
      raise_of_sexp ~payload:[ "unparsed", Sexp.List sorted ] "unexpected fields"
    | Large s ->
      if not (String.Map.is_empty s)
      then (
        let payload =
          [ ( "unparsed"
            , Sexp.List
                (String.Map.to_list_map s ~f:(fun k v -> Sexp.List [ Sexp.Atom k; v ])) )
          ]
        in
        raise_of_sexp ~payload "unexpected fields")
  ;;

  let rec validate_small n = function
    | [] -> `Small
    | _ :: _ when n = small_limit -> `Large
    | Sexp.List [ Atom _; _ ] :: rest -> validate_small (n + 1) rest
    | _ :: _ -> raise_of_sexp "unable to read field"
  ;;

  let rec mem_key (k : string) = function
    | [] -> false
    | Sexp.List [ Atom k'; _ ] :: rest -> String.equal k k' || mem_key k rest
    | _ :: _ -> Code_error.raise "Conv.Fields: malformed field entry" []
  ;;

  let rec check_no_dups = function
    | [] | [ _ ] -> ()
    | Sexp.List [ Atom k; _ ] :: rest ->
      if mem_key k rest
      then raise_of_sexp "duplicate fields" ~payload:[ "field", Atom k ]
      else check_no_dups rest
    | _ :: _ -> Code_error.raise "Conv.Fields: malformed field entry" []
  ;;

  let of_sexp (x : Sexp.t) =
    match x with
    | Atom _ -> raise_of_sexp "Unexpected atom"
    | List xs ->
      (match validate_small 0 xs with
       | `Small ->
         check_no_dups xs;
         Small xs
       | `Large ->
         (match
            String.Map.of_list_map xs ~f:(function
              | List [ Atom s; v ] -> s, v
              | _ -> raise_of_sexp "unable to read field")
          with
          | Error (s, _, _) ->
            raise_of_sexp "duplicate fields" ~payload:[ "field", Atom s ]
          | Ok s -> Large s))
  ;;

  let rec take_field name acc = function
    | [] -> None
    | (Sexp.List [ Atom k; v ] as entry) :: rest ->
      if String.equal k name
      then Some (v, List.rev_append acc rest)
      else take_field name (entry :: acc) rest
    | _ :: _ -> Code_error.raise "Conv.Fields: malformed field entry" []
  ;;

  let optional t name =
    match t with
    | Small xs ->
      (match take_field name [] xs with
       | None -> None, t
       | Some (v, rest) -> Some v, Small rest)
    | Large m ->
      (match String.Map.find m name with
       | None -> None, t
       | Some v -> Some v, Large (String.Map.remove m name))
  ;;

  let required t name =
    match t with
    | Small xs ->
      (match take_field name [] xs with
       | Some (v, rest) -> v, Small rest
       | None -> raise_of_sexp "missing required field" ~payload:[ "name", Atom name ])
    | Large m ->
      (match String.Map.find m name with
       | Some v -> v, Large (String.Map.remove m name)
       | None -> raise_of_sexp "missing required field" ~payload:[ "name", Atom name ])
  ;;
end

type values = Sexp.t
type fields = Fields.t

type ('a, 'kind) t =
  | String : (string, values) t
  | Int : (int, values) t
  | Float : (float, values) t
  | Unit : (unit, values) t
  | Char : (char, values) t
  | Iso : ('a, 'kind) t * ('a -> 'b) * ('b -> 'a) -> ('b, 'kind) t
  | Iso_result : ('a, 'kind) t * ('a -> ('b, exn) result) * ('b -> 'a) -> ('b, 'kind) t
  | Both :
      (* Invariant: field names must be different *)
      ('a, fields) t
      * ('b, fields) t
      -> ('a * 'b, fields) t
  | Sexp : (Sexp.t, values) t
  | List : ('a, values) t -> ('a list, values) t
  | Field : string * 'a field -> ('a, fields) t
  | Enum : (string * 'a) list -> ('a, values) t
  | Sum : 'a econstr list * ('a -> case) -> ('a, values) t
  | Pair : ('a, values) t * ('b, values) t -> ('a * 'b, values) t
  | Triple : ('a, values) t * ('b, values) t * ('c, values) t -> ('a * 'b * 'c, values) t
  | Fdecl : int * ('a, 'k) t Fdecl.t -> ('a, 'k) t
  | Either :
      (* Invariant: field names must be different *)
      ('a, fields) t
      * ('b, fields) t
      -> (('a, 'b) Either.t, fields) t
  | Record : ('a, fields) t -> ('a, values) t
  | Record_fields : ('a, 'a) record_builder -> ('a, fields) t

and ('record, 'remaining) record_builder =
  | Make : 'constructor -> ('record, 'constructor) record_builder
  | Add :
      ('record, 'a -> 'remaining) record_builder * ('a, fields) t * ('record -> 'a)
      -> ('record, 'remaining) record_builder

and ('a, 'arg) constr =
  { (* TODO allow constructors without an argument *)
    name : string
  ; arg : ('arg, values) t
  ; inj : 'arg -> 'a
  }

and 'a econstr = Constr : ('a, 'arg) constr -> 'a econstr
and case = Case : 'arg * ('a, 'arg) constr -> case

and 'a field =
  | Required : ('a, values) t -> 'a field
  | Optional : ('a, values) t -> 'a option field

type 'a value = ('a, values) t

let case a c = Case (a, c)
let constr name arg inj = { name; arg; inj }
let econstr c = Constr c
let both x y = Both (x, y)
let list x = List x
let sum x y = Sum (x, y)
let pair x y = Pair (x, y)
let triple x y z = Triple (x, y, z)
let string = String
let int = Int
let float = Float
let unit = Unit

let option x =
  let none = constr "None" unit (fun () -> None) in
  let some = constr "Some" x (fun x -> Some x) in
  sum
    [ econstr none; econstr some ]
    (function
      | None -> case () none
      | Some s -> case s some)
;;

let char = Char

let sexp_for_digest t =
  let rec iter : type a b. int list -> (a, b) t -> Sexp.t =
    fun ids -> function
      | String -> Atom "String"
      | Int -> Atom "Int"
      | Float -> Atom "Float"
      | Unit -> Atom "Unit"
      | Char -> Atom "Char"
      | Iso (t, _, _) -> List [ Atom "Iso"; iter ids t ]
      | Iso_result (t, _, _) -> List [ Atom "Iso_result"; iter ids t ]
      | Both (a, b) -> List [ Atom "Both"; iter ids a; iter ids b ]
      | Sexp -> Atom "Sexp"
      | List t -> List [ Atom "List"; iter ids t ]
      | Field (name, field) ->
        let field : Sexp.t =
          match field with
          | Required t -> List [ Atom "Required"; iter ids t ]
          | Optional t -> List [ Atom "Optional"; iter ids t ]
        in
        List [ Atom "Field"; Atom name; field ]
      | Enum cases ->
        List (Atom "Enum" :: List.map cases ~f:(fun (name, _) : Sexp.t -> Atom name))
      | Sum (constrs, _) ->
        List
          (Atom "Sum"
           :: List.map constrs ~f:(fun (Constr { name; arg; inj = _ }) : Sexp.t ->
             List [ Atom name; iter ids arg ]))
      | Pair (a, b) -> List [ Atom "Pair"; iter ids a; iter ids b ]
      | Triple (a, b, c) -> List [ Atom "Triple"; iter ids a; iter ids b; iter ids c ]
      | Fdecl (id, fdecl) ->
        (* Although the id is represented as an auto-incrementing integer, we
         find De Bruijn indices to put in the digest so that equivalent
         structures produce the same digest. *)
        (match List.findi ids ~f:(Int.equal id) with
         | Some (_, index) -> List [ Atom "Recurse"; Atom (Int.to_string index) ]
         | None -> List [ Atom "Fixpoint"; iter (id :: ids) (Fdecl.get fdecl) ])
      | Either (a, b) -> List [ Atom "Either"; iter ids a; iter ids b ]
      | Record t -> List [ Atom "Record"; iter ids t ]
      | Record_fields builder ->
        List (Atom "Record_fields" :: record_fields ids builder [])
  and record_fields
    : type r f. int list -> (r, f) record_builder -> Sexp.t list -> Sexp.t list
    =
    fun ids builder acc ->
    match builder with
    | Make _ -> acc
    | Add (builder, fields, _) -> record_fields ids builder (iter ids fields :: acc)
  in
  iter [] t
;;

let to_sexp : 'a. ('a, values) t -> 'a -> Sexp.t =
  let rec value : type a. (a, values) t -> a -> Sexp.t =
    fun t a ->
    match t with
    | String -> Atom a
    | Int -> Atom (Int.to_string a)
    | Float -> Atom (Float.to_string a)
    | Unit -> List []
    | Char -> Atom (String.make 1 a)
    | Sexp -> a
    | Fdecl (_, t) -> value (Fdecl.get t) a
    | List t -> List (List.map a ~f:(value t))
    | Pair (x, y) ->
      let a, b = a in
      List [ value x a; value y b ]
    | Triple (x, y, z) ->
      let a, b, c = a in
      List [ value x a; value y b; value z c ]
    | Record r ->
      let entries = fields r a [] in
      let entries =
        match entries with
        | [] | [ _ ] -> entries
        | _ -> Stdlib.List.sort compare_field entries
      in
      List entries
    | Iso_result (t, _, from) -> value t (from a)
    | Iso (t, _, from) -> value t (from a)
    | Sum (_, constr) ->
      let (Case (a, constr)) = constr a in
      let arg = value constr.arg a in
      Sexp.List [ Atom constr.name; arg ]
    | Enum choices ->
      let rec find = function
        | [] ->
          let open Dyn in
          Code_error.raise
            "enum does not include this value"
            [ "valid values", list (fun (x, _) -> string x) choices ]
        | (s, a') :: rest -> if Poly.equal a a' then Sexp.Atom s else find rest
      in
      find choices
  and fields : type a. (a, fields) t -> a -> Sexp.t list -> Sexp.t list =
    fun t a acc ->
    match t with
    | Fdecl (_, t) -> fields (Fdecl.get t) a acc
    | Record_fields builder -> record_fields builder a acc
    | Field (name, spec) ->
      (match spec with
       | Required t -> Sexp.List [ Atom name; value t a ] :: acc
       | Optional t ->
         (match a with
          | None -> acc
          | Some a -> Sexp.List [ Atom name; value t a ] :: acc))
    | Iso_result (t, _, from) -> fields t (from a) acc
    | Iso (t, _, from) -> fields t (from a) acc
    | Both (x, y) ->
      let a, b = a in
      fields y b (fields x a acc)
    | Either (x, y) ->
      (match a with
       | Left a -> fields x a acc
       | Right a -> fields y a acc)
  and record_fields : type r f. (r, f) record_builder -> r -> Sexp.t list -> Sexp.t list =
    fun builder a acc ->
    match builder with
    | Make _ -> acc
    | Add (builder, spec, get) ->
      let acc = fields spec (get a) acc in
      record_fields builder a acc
  in
  value
;;

let of_sexp : 'a. ('a, values) t -> Sexp.t -> 'a =
  let rec value : type a. (a, values) t -> Sexp.t -> a =
    fun t ctx ->
    match t with
    | String ->
      (match ctx with
       | Atom s -> s
       | List _ as list ->
         raise_of_sexp ~payload:[ "list", list ] "string: expected atom. received list")
    | Int ->
      (match ctx with
       | List _ as list ->
         raise_of_sexp ~payload:[ "list", list ] "int: expected atom. received list"
       | Atom s ->
         (match Int.of_string s with
          | None -> raise_of_sexp "unable to read int"
          | Some i -> i))
    | Float ->
      (match ctx with
       | List _ as list ->
         raise_of_sexp ~payload:[ "list", list ] "float: expected atom. received list"
       | Atom s ->
         (match Float.of_string_opt s with
          | None -> raise_of_sexp "unable to read float"
          | Some i -> i))
    | Unit ->
      (match ctx with
       | List [] -> ()
       | _ -> raise_of_sexp "expected empty list")
    | Char ->
      (match ctx with
       | Atom s ->
         if String.length s = 1
         then s.[0]
         else raise_of_sexp "expected only a single character"
       | List _ -> raise_of_sexp "expected a string of length 1")
    | Sexp -> ctx
    | Fdecl (_, t) -> value (Fdecl.get t) ctx
    | List t ->
      (match ctx with
       | List xs -> List.map xs ~f:(value t)
       | Atom _ -> raise_of_sexp "expected list")
    | Pair (x, y) ->
      (match ctx with
       | List [ a; b ] -> value x a, value y b
       | _ -> raise_of_sexp "expected field entry")
    | Triple (x, y, z) ->
      (match ctx with
       | List [ a; b; c ] -> value x a, value y b, value z c
       | _ -> raise_of_sexp "expected field entry")
    | Record r ->
      let (f : Fields.t) = Fields.of_sexp ctx in
      let a, f = fields r f in
      Fields.check_empty f;
      a
    | Iso (t, f, _) -> f (value t ctx)
    | Iso_result (t, f, _) ->
      (match f (value t ctx) with
       | Error (Of_sexp _ as exn) -> raise exn
       | Error exn -> raise_of_sexp (Printexc.to_string exn)
       | Ok a -> a)
    | Sum (constrs, _) ->
      (match ctx with
       | List [ Atom head; args ] ->
         let rec find = function
           | [] -> raise_of_sexp "invalid constructor name"
           | Constr c :: rest ->
             if String.equal head c.name then c.inj (value c.arg args) else find rest
         in
         find constrs
       | _ -> raise_of_sexp "expected constructor")
    | Enum choices ->
      (match ctx with
       | List _ -> raise_of_sexp "expected list"
       | Atom a ->
         (match List.assoc choices a with
          | None -> raise_of_sexp "unable to read enum"
          | Some s -> s))
  and fields : type a. (a, fields) t -> Fields.t -> a * Fields.t =
    fun t ctx ->
    match t with
    | Fdecl (_, t) -> fields (Fdecl.get t) ctx
    | Record_fields builder -> record_fields builder ctx
    | Field (name, spec) ->
      (match spec with
       | Required v ->
         let field, rest = Fields.required ctx name in
         value v field, rest
       | Optional v ->
         let field, rest = Fields.optional ctx name in
         let a =
           match field with
           | None -> None
           | Some f -> Some (value v f)
         in
         a, rest)
    | Either (x, y) ->
      (try
         (* TODO share computation somehow *)
         let a, rest = fields x ctx in
         Left a, rest
       with
       | Of_sexp _ ->
         let a, rest = fields y ctx in
         Right a, rest)
    | Iso (t, f, _) ->
      let a, rest = fields t ctx in
      f a, rest
    | Iso_result (t, f, _) ->
      let a, rest = fields t ctx in
      (match f a with
       | Error (Of_sexp _ as exn) -> raise exn
       | Error exn -> raise_of_sexp (Printexc.to_string exn)
       | Ok a -> a, rest)
    | Both (x, y) ->
      let a, rest = fields x ctx in
      let b, rest = fields y rest in
      (a, b), rest
  and record_fields : type r f. (r, f) record_builder -> Fields.t -> f * Fields.t =
    fun builder ctx ->
    match builder with
    | Make constructor -> constructor, ctx
    | Add (builder, spec, _) ->
      let constructor, rest = record_fields builder ctx in
      let a, rest = fields spec rest in
      constructor a, rest
  in
  value
;;

let of_sexp conv sexp =
  match of_sexp conv sexp with
  | s -> Ok s
  | exception Of_sexp e -> Error e
;;

let record r = Record r
let either x y = Either (x, y)
let iso a t f = Iso (a, t, f)
let iso_result a t f = Iso_result (a, t, f)
let field name spec = Field (name, spec)
let enum choices = Enum choices
let bool = enum Bool.all

module Record = struct
  type ('record, 'remaining) builder = ('record, 'remaining) record_builder

  let make constructor = Make constructor
  let add fields ~get builder = Add (builder, fields, get)
  let field name spec ~get builder = add (field name spec) ~get builder
  let finish builder = Record_fields builder
end

let three a b c =
  Record.make (fun x y z -> x, y, z)
  |> Record.add a ~get:(fun (x, _, _) -> x)
  |> Record.add b ~get:(fun (_, y, _) -> y)
  |> Record.add c ~get:(fun (_, _, z) -> z)
  |> Record.finish
;;

let four a b c d =
  Record.make (fun w x y z -> w, x, y, z)
  |> Record.add a ~get:(fun (w, _, _, _) -> w)
  |> Record.add b ~get:(fun (_, x, _, _) -> x)
  |> Record.add c ~get:(fun (_, _, y, _) -> y)
  |> Record.add d ~get:(fun (_, _, _, z) -> z)
  |> Record.finish
;;

let five a b c d e =
  Record.make (fun a b c d e -> a, b, c, d, e)
  |> Record.add a ~get:(fun (a, _, _, _, _) -> a)
  |> Record.add b ~get:(fun (_, b, _, _, _) -> b)
  |> Record.add c ~get:(fun (_, _, c, _, _) -> c)
  |> Record.add d ~get:(fun (_, _, _, d, _) -> d)
  |> Record.add e ~get:(fun (_, _, _, _, e) -> e)
  |> Record.finish
;;

let six a b c d e f =
  Record.make (fun a b c d e f -> a, b, c, d, e, f)
  |> Record.add a ~get:(fun (a, _, _, _, _, _) -> a)
  |> Record.add b ~get:(fun (_, b, _, _, _, _) -> b)
  |> Record.add c ~get:(fun (_, _, c, _, _, _) -> c)
  |> Record.add d ~get:(fun (_, _, _, d, _, _) -> d)
  |> Record.add e ~get:(fun (_, _, _, _, e, _) -> e)
  |> Record.add f ~get:(fun (_, _, _, _, _, f) -> f)
  |> Record.finish
;;

let seven a b c d e f g =
  Record.make (fun a b c d e f g -> a, b, c, d, e, f, g)
  |> Record.add a ~get:(fun (a, _, _, _, _, _, _) -> a)
  |> Record.add b ~get:(fun (_, b, _, _, _, _, _) -> b)
  |> Record.add c ~get:(fun (_, _, c, _, _, _, _) -> c)
  |> Record.add d ~get:(fun (_, _, _, d, _, _, _) -> d)
  |> Record.add e ~get:(fun (_, _, _, _, e, _, _) -> e)
  |> Record.add f ~get:(fun (_, _, _, _, _, f, _) -> f)
  |> Record.add g ~get:(fun (_, _, _, _, _, _, g) -> g)
  |> Record.finish
;;

let eight a b c d e f g h =
  Record.make (fun a b c d e f g h -> a, b, c, d, e, f, g, h)
  |> Record.add a ~get:(fun (a, _, _, _, _, _, _, _) -> a)
  |> Record.add b ~get:(fun (_, b, _, _, _, _, _, _) -> b)
  |> Record.add c ~get:(fun (_, _, c, _, _, _, _, _) -> c)
  |> Record.add d ~get:(fun (_, _, _, d, _, _, _, _) -> d)
  |> Record.add e ~get:(fun (_, _, _, _, e, _, _, _) -> e)
  |> Record.add f ~get:(fun (_, _, _, _, _, f, _, _) -> f)
  |> Record.add g ~get:(fun (_, _, _, _, _, _, g, _) -> g)
  |> Record.add h ~get:(fun (_, _, _, _, _, _, _, h) -> h)
  |> Record.finish
;;

let sexp = Sexp
let required x = Required x
let optional x = Optional x
let fdecl_id = ref 0

let fixpoint f =
  let fdecl = Fdecl.create Dyn.opaque in
  let id = !fdecl_id in
  incr fdecl_id;
  let result = Fdecl (id, fdecl) in
  Fdecl.set fdecl (f result);
  result
;;

let error e = raise (Of_sexp e)
