open Import
open Types

module Staged = struct
  type decode_error =
    | Wire of Response.Error.t
    | Conversion of Response.Error.t

  type ('req, 'resp) request =
    { encode_req : 'req -> Call.t
    ; decode_resp : Csexp.t -> ('resp, decode_error) result
    }

  type 'payload notification = { encode : 'payload -> Call.t }

  type 'resp poll =
    { poll : (Id.t, 'resp option) request
    ; cancel : Id.t notification
    }
end

module Description = struct
  module T = struct
    type t =
      { method_ : Method.Name.t
      ; version : Method.Version.t
      }

    let compare
          { method_ = a_method; version = a_version }
          { method_ = b_method; version = b_version }
      =
      match Method.Name.compare a_method b_method with
      | Ordering.Eq -> Int.compare a_version b_version
      | ord -> ord
    ;;

    let equal
          { method_ = a_method; version = a_version }
          { method_ = b_method; version = b_version }
      =
      Method.Name.equal a_method b_method && Int.equal a_version b_version
    ;;

    let repr =
      Repr.record
        "Decl.Description"
        [ Repr.field "method_" Method.Name.repr ~get:(fun { method_; _ } -> method_)
        ; Repr.field "version" Repr.int ~get:(fun { version; _ } -> version)
        ]
    ;;

    let to_dyn = Repr.to_dyn repr
  end

  include T
  module C = Comparable.Make (T)
  module Map = C.Map
end

module Shape = struct
  type t =
    | Request of
        { req : Sexp.t
        ; resp : Sexp.t
        }
    | Notification of { payload : Sexp.t }

  let equal a b =
    Stdune.phys_equal a b
    ||
    match a, b with
    | Request { req = a_req; resp = a_resp }, Request { req = b_req; resp = b_resp } ->
      Sexp.equal a_req b_req && Sexp.equal a_resp b_resp
    | Notification { payload = a_payload }, Notification { payload = b_payload } ->
      Sexp.equal a_payload b_payload
    | Request _, Notification _ | Notification _, Request _ -> false
  ;;

  let repr =
    Repr.variant
      "Decl.Shape"
      [ Repr.case "Request" (Repr.pair Repr.string Repr.string) ~proj:(function
          | Request { req; resp } -> Some (Sexp.to_string req, Sexp.to_string resp)
          | Notification _ -> None)
      ; Repr.case "Notification" Repr.string ~proj:(function
          | Notification { payload } -> Some (Sexp.to_string payload)
          | Request _ -> None)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr
end

module Spec = struct
  module Request = struct
    type ('req, 'resp) t =
      { method_ : Method.Name.t
      ; version : Method.Version.t
      ; req : 'req Conv.value
      ; resp : 'resp Conv.value
      ; shape : Shape.t Lazy.t
      }

    let create ~method_ ~version ~req ~resp =
      let shape =
        lazy
          (Shape.Request
             { req = Conv.sexp_for_digest req; resp = Conv.sexp_for_digest resp })
      in
      { method_; version; req; resp; shape }
    ;;

    let description { method_; version; _ } = { Description.method_; version }
    let shape { shape; _ } = Lazy.force shape
  end

  module Notification = struct
    type 'payload t =
      { method_ : Method.Name.t
      ; version : Method.Version.t
      ; payload : 'payload Conv.value
      ; shape : Shape.t Lazy.t
      }

    let create ~method_ ~version ~payload =
      let shape = lazy (Shape.Notification { payload = Conv.sexp_for_digest payload }) in
      { method_; version; payload; shape }
    ;;

    let description { method_; version; _ } = { Description.method_; version }
    let shape { shape; _ } = Lazy.force shape
  end
end

let poll_spec ~name ~version ~resp =
  Spec.Request.create
    ~method_:(Method.Name.of_string ("poll/" ^ name))
    ~version
    ~req:Id.sexp
    ~resp:(Conv.option resp)
;;

let cancel_spec ~name =
  Spec.Notification.create
    ~method_:(Method.Name.of_string ("cancel-poll/" ^ name))
    ~version:1
    ~payload:Id.sexp
;;

let code_error ~message exn =
  let payload = Sexp.Atom (Printexc.to_string exn) in
  Error (Response.Error.create ~message ~kind:Code_error ~payload ())
;;

let duplicate_descriptions_error dups =
  Code_error.raise
    "Duplicate RPCs in Decl.Callee"
    [ "duplicated", Dyn.list Description.to_dyn dups ]
;;

let validate_map map =
  let entries, dups =
    Description.Map.foldi map ~init:([], []) ~f:(fun desc value (entries, dups) ->
      match value with
      | Ok entry -> (desc, entry) :: entries, dups
      | Error () -> entries, desc :: dups)
  in
  match List.rev dups with
  | [] -> Ok (List.rev entries)
  | dups -> Error dups
;;

let merge_callee_maps ts =
  List.fold_left ts ~init:Description.Map.empty ~f:(fun acc t ->
    Description.Map.union acc t ~f:(fun _ _ _ -> Some (Error ())))
;;

let add_callee_entry map desc entry =
  Description.Map.update map desc ~f:(function
    | None -> Some (Ok entry)
    | Some _ -> Some (Error ()))
;;

let map_callee_entries map ~f =
  Description.Map.map map ~f:(function
    | Error () -> Error ()
    | Ok entry -> Ok (f entry))
;;

let callee_shapes map ~shape =
  Result.map (validate_map map) ~f:(List.map ~f:(fun (desc, entry) -> desc, shape entry))
;;

let callee_shapes_exn map ~shape =
  match callee_shapes map ~shape with
  | Ok s -> s
  | Error dups -> duplicate_descriptions_error dups
;;

module Callee = struct
  module Request = struct
    type ('req, 'resp) entry =
      | Entry :
          { spec : ('wire_req, 'wire_resp) Spec.Request.t
          ; decode_req : 'wire_req -> ('req, Response.Error.t) result
          ; encode_resp : 'resp -> ('wire_resp, Response.Error.t) result
          }
          -> ('req, 'resp) entry

    type ('req, 'resp) t = (('req, 'resp) entry, unit) result Description.Map.t

    type ('req, 'resp) handler =
      { decode_req : Csexp.t -> ('req, Response.Error.t) result
      ; encode_resp : 'resp -> (Csexp.t, Response.Error.t) result
      }

    let make_entry spec = Entry { spec; decode_req = Result.ok; encode_resp = Result.ok }

    let singleton spec =
      Description.Map.singleton (Spec.Request.description spec) (Ok (make_entry spec))
    ;;

    let of_list = merge_callee_maps
    let add spec t = add_callee_entry t (Spec.Request.description spec) (make_entry spec)

    let map_req_result t ~f =
      map_callee_entries t ~f:(fun (Entry { spec; decode_req; encode_resp }) ->
        let decode_req w = Result.bind (decode_req w) ~f in
        Entry { spec; decode_req; encode_resp })
    ;;

    let map_req t ~f =
      map_callee_entries t ~f:(fun (Entry { spec; decode_req; encode_resp }) ->
        let decode_req w = Result.map (decode_req w) ~f in
        Entry { spec; decode_req; encode_resp })
    ;;

    let map_resp_result t ~f =
      map_callee_entries t ~f:(fun (Entry { spec; decode_req; encode_resp }) ->
        let encode_resp r = Result.bind (f r) ~f:encode_resp in
        Entry { spec; decode_req; encode_resp })
    ;;

    let map_resp t ~f =
      map_callee_entries t ~f:(fun (Entry { spec; decode_req; encode_resp }) ->
        let encode_resp r = encode_resp (f r) in
        Entry { spec; decode_req; encode_resp })
    ;;

    let entry_shape (Entry { spec; _ }) = Spec.Request.shape spec
    let shapes t = callee_shapes t ~shape:entry_shape
    let shapes_exn t = callee_shapes_exn t ~shape:entry_shape

    let decode_entry (Entry { spec = { req; _ }; decode_req; _ }) params =
      match
        match Conv.of_sexp req params with
        | Error e -> Error (Response.Error.of_conv e)
        | Ok wire_req -> decode_req wire_req
      with
      | res -> res
      | exception Response.Error.E err -> Error err
      | exception e -> code_error ~message:"Unable to decode request" e
    ;;

    let encode_entry (Entry { spec = { resp; _ }; encode_resp; _ }) value =
      match
        match encode_resp value with
        | Error _ as err -> err
        | Ok wire_resp -> Ok (Conv.to_sexp resp wire_resp)
      with
      | res -> res
      | exception Response.Error.E err -> Error err
      | exception e -> code_error ~message:"Unable to encode response" e
    ;;

    let handlers_exn t =
      match validate_map t with
      | Error dups -> duplicate_descriptions_error dups
      | Ok entries ->
        List.map entries ~f:(fun (desc, entry) ->
          desc, { decode_req = decode_entry entry; encode_resp = encode_entry entry })
    ;;
  end

  module Notification = struct
    type 'payload entry =
      | Entry :
          { spec : 'wire Spec.Notification.t
          ; decode : 'wire -> ('payload, Response.Error.t) result
          }
          -> 'payload entry

    type 'payload t = ('payload entry, unit) result Description.Map.t

    let make_entry spec = Entry { spec; decode = Result.ok }

    let singleton spec =
      Description.Map.singleton
        (Spec.Notification.description spec)
        (Ok (make_entry spec))
    ;;

    let of_list = merge_callee_maps

    let add spec t =
      add_callee_entry t (Spec.Notification.description spec) (make_entry spec)
    ;;

    let map_payload t ~f =
      map_callee_entries t ~f:(fun (Entry { spec; decode }) ->
        let decode w = Result.map (decode w) ~f in
        Entry { spec; decode })
    ;;

    let entry_shape (Entry { spec; _ }) = Spec.Notification.shape spec
    let shapes t = callee_shapes t ~shape:entry_shape
    let shapes_exn t = callee_shapes_exn t ~shape:entry_shape

    let decode_entry (Entry { spec = { payload; _ }; decode }) params =
      match
        match Conv.of_sexp payload params with
        | Error e -> Error (Response.Error.of_conv e)
        | Ok wire_payload -> decode wire_payload
      with
      | res -> res
      | exception Response.Error.E err -> Error err
      | exception e -> code_error ~message:"Unable to decode notification" e
    ;;

    let handlers_exn t =
      match validate_map t with
      | Error dups -> duplicate_descriptions_error dups
      | Ok entries -> List.map entries ~f:(fun (desc, entry) -> desc, decode_entry entry)
    ;;
  end

  module Poll = struct
    type 'a t =
      { poll : (Id.t, 'a option) Request.t
      ; cancel : Id.t Notification.t
      }

    let make ~poll ~cancel = { poll; cancel }

    let singleton ~name ~version ~resp =
      { poll = Request.singleton (poll_spec ~name ~version ~resp)
      ; cancel = Notification.singleton (cancel_spec ~name)
      }
    ;;

    let add { poll; cancel } ~name ~version ~resp =
      let poll = Request.add (poll_spec ~name ~version ~resp) poll in
      let cancel_spec = cancel_spec ~name in
      let cancel_desc = Spec.Notification.description cancel_spec in
      let cancel =
        if Description.Map.mem cancel cancel_desc
        then cancel
        else Notification.add cancel_spec cancel
      in
      { poll; cancel }
    ;;

    let map_resp { poll; cancel } ~f =
      { poll = Request.map_resp poll ~f:(Option.map ~f); cancel }
    ;;

    let poll { poll; _ } = poll
    let cancel { cancel; _ } = cancel
  end
end

let no_common_version_error descriptions =
  let descs = Nonempty_list.to_list descriptions in
  let unique_methods =
    List.fold_left
      descs
      ~init:Method.Name.Map.empty
      ~f:(fun acc { Description.method_; _ } -> Method.Name.Map.set acc method_ ())
  in
  let payload =
    match Method.Name.Map.keys unique_methods with
    | [ method_ ] -> Sexp.record [ "method", Atom (Method.Name.to_string method_) ]
    | _ ->
      let methods =
        List.map descs ~f:(fun { Description.method_; version } ->
          Sexp.List [ Atom (Method.Name.to_string method_); Atom (Int.to_string version) ])
      in
      Sexp.record [ "methods", Sexp.List methods ]
  in
  Error
    (Version_error.create
       ~message:"remote and local have no common version for method"
       ~payload
       ())
;;

let menu_matches menu { Description.method_; version } =
  match Menu.find menu method_ with
  | Some selected -> Int.equal selected version
  | None -> false
;;

let concat_nonempty ((head :: tail) :: rest : _ Nonempty_list.t Nonempty_list.t) =
  Nonempty_list.(head :: List.append tail (List.concat_map rest ~f:Nonempty_list.to_list))
;;

module Caller = struct
  module Request = struct
    type ('req, 'resp) strategy =
      | Strategy :
          { spec : ('wire_req, 'wire_resp) Spec.Request.t
          ; encode_req : 'req -> 'wire_req
          ; decode_resp : 'wire_resp -> ('resp, Response.Error.t) result
          }
          -> ('req, 'resp) strategy

    type ('req, 'resp) t = ('req, 'resp) strategy Nonempty_list.t

    let make_strategy spec =
      Strategy { spec; encode_req = Fun.id; decode_resp = Result.ok }
    ;;

    let strategy_desc (Strategy { spec; _ }) = Spec.Request.description spec
    let strategy_shape (Strategy { spec; _ }) = Spec.Request.shape spec
    let singleton spec : _ t = [ make_strategy spec ]
    let add spec t : _ t = make_strategy spec :: Nonempty_list.to_list t
    let of_list_decreasing_preference = concat_nonempty

    let map_strategy_req (Strategy { spec; encode_req; decode_resp }) ~f =
      let encode_req r = encode_req (f r) in
      Strategy { spec; encode_req; decode_resp }
    ;;

    let map_strategy_resp (Strategy { spec; encode_req; decode_resp }) ~f =
      let decode_resp w = Result.map (decode_resp w) ~f in
      Strategy { spec; encode_req; decode_resp }
    ;;

    let map_strategy_resp_result (Strategy { spec; encode_req; decode_resp }) ~f =
      let decode_resp w = Result.bind (decode_resp w) ~f in
      Strategy { spec; encode_req; decode_resp }
    ;;

    let map_req t ~f = Nonempty_list.map t ~f:(map_strategy_req ~f)
    let map_resp t ~f = Nonempty_list.map t ~f:(map_strategy_resp ~f)
    let map_resp_result t ~f = Nonempty_list.map t ~f:(map_strategy_resp_result ~f)
    let descriptions t = Nonempty_list.map t ~f:strategy_desc
    let shapes t = Nonempty_list.map t ~f:(fun s -> strategy_desc s, strategy_shape s)

    let stage_strategy
          (Strategy
             { spec = { method_; req = req_conv; resp = resp_conv; _ }
             ; encode_req
             ; decode_resp
             })
      =
      let encode_req req =
        { Call.method_; params = Conv.to_sexp req_conv (encode_req req) }
      in
      let decode_resp sexp =
        match Conv.of_sexp resp_conv sexp with
        | Error e -> Error (Staged.Wire (Response.Error.of_conv e))
        | Ok wire_resp ->
          (match decode_resp wire_resp with
           | Ok _ as ok -> ok
           | Error e -> Error (Staged.Conversion e)
           | exception Response.Error.E e -> Error (Staged.Conversion e)
           | exception e ->
             let payload = Sexp.Atom (Printexc.to_string e) in
             Error
               (Staged.Conversion
                  (Response.Error.create
                     ~message:"Unable to decode response"
                     ~kind:Code_error
                     ~payload
                     ())))
      in
      { Staged.encode_req; decode_resp }
    ;;

    let prepare t menu =
      match
        List.find (Nonempty_list.to_list t) ~f:(fun s ->
          menu_matches menu (strategy_desc s))
      with
      | None -> no_common_version_error (descriptions t)
      | Some strategy -> Ok (stage_strategy strategy)
    ;;
  end

  module Notification = struct
    type 'payload strategy =
      | Strategy :
          { spec : 'wire Spec.Notification.t
          ; encode : 'payload -> 'wire
          }
          -> 'payload strategy

    type 'payload t = 'payload strategy Nonempty_list.t

    let make_strategy spec = Strategy { spec; encode = Fun.id }
    let strategy_desc (Strategy { spec; _ }) = Spec.Notification.description spec
    let strategy_shape (Strategy { spec; _ }) = Spec.Notification.shape spec
    let singleton spec : _ t = [ make_strategy spec ]
    let add spec t : _ t = make_strategy spec :: Nonempty_list.to_list t

    let map_payload t ~f =
      Nonempty_list.map t ~f:(fun (Strategy { spec; encode }) ->
        let encode p = encode (f p) in
        Strategy { spec; encode })
    ;;

    let descriptions t = Nonempty_list.map t ~f:strategy_desc
    let shapes t = Nonempty_list.map t ~f:(fun s -> strategy_desc s, strategy_shape s)

    let stage_strategy
          (Strategy { spec = { method_; payload = payload_conv; _ }; encode })
      =
      let encode payload =
        { Call.method_; params = Conv.to_sexp payload_conv (encode payload) }
      in
      { Staged.encode }
    ;;

    let prepare t menu =
      match
        List.find (Nonempty_list.to_list t) ~f:(fun s ->
          menu_matches menu (strategy_desc s))
      with
      | None -> no_common_version_error (descriptions t)
      | Some strategy -> Ok (stage_strategy strategy)
    ;;
  end

  module Poll = struct
    type 'a entry =
      { poll : (Id.t, 'a option) Request.strategy
      ; cancel : Id.t Notification.strategy
      }

    type 'a t = 'a entry Nonempty_list.t

    let make ~(poll : (Id.t, 'a option) Request.t) ~(cancel : Id.t Notification.t) : 'a t =
      let p0 = Nonempty_list.hd poll in
      let c0 = Nonempty_list.hd cancel in
      let rest =
        List.concat_map (Nonempty_list.to_list poll) ~f:(fun p ->
          List.map (Nonempty_list.to_list cancel) ~f:(fun c -> { poll = p; cancel = c }))
        |> List.tl
      in
      Nonempty_list.({ poll = p0; cancel = c0 } :: rest)
    ;;

    let make_entry ~name ~version ~resp =
      { poll = Request.make_strategy (poll_spec ~name ~version ~resp)
      ; cancel = Notification.make_strategy (cancel_spec ~name)
      }
    ;;

    let singleton ~name ~version ~resp : _ t = [ make_entry ~name ~version ~resp ]

    let add t ~name ~version ~resp : _ t =
      make_entry ~name ~version ~resp :: Nonempty_list.to_list t
    ;;

    let map_resp t ~f =
      Nonempty_list.map t ~f:(fun { poll; cancel } ->
        { poll = Request.map_strategy_resp poll ~f:(Option.map ~f); cancel })
    ;;

    let poll t = Nonempty_list.map t ~f:(fun { poll; _ } -> poll)
    let cancel t = Nonempty_list.map t ~f:(fun { cancel; _ } -> cancel)

    let prepare t ~poll_menu ~cancel_menu =
      match
        List.find (Nonempty_list.to_list t) ~f:(fun { poll; cancel } ->
          menu_matches poll_menu (Request.strategy_desc poll)
          && menu_matches cancel_menu (Notification.strategy_desc cancel))
      with
      | Some { poll; cancel } ->
        Ok
          { Staged.poll = Request.stage_strategy poll
          ; cancel = Notification.stage_strategy cancel
          }
      | None ->
        if
          List.exists (Nonempty_list.to_list t) ~f:(fun { poll; _ } ->
            menu_matches poll_menu (Request.strategy_desc poll))
        then no_common_version_error (Notification.descriptions (cancel t))
        else no_common_version_error (Request.descriptions (poll t))
    ;;
  end
end

module Both = struct
  module Request = struct
    type ('req, 'resp) t =
      { caller : ('req, 'resp) Caller.Request.t
      ; callee : ('req, 'resp) Callee.Request.t
      }

    let singleton spec =
      { caller = Caller.Request.singleton spec; callee = Callee.Request.singleton spec }
    ;;

    let add spec { caller; callee } =
      { caller = Caller.Request.add spec caller; callee = Callee.Request.add spec callee }
    ;;

    let map_req { caller; callee } ~upgrade ~downgrade =
      { caller = Caller.Request.map_req caller ~f:downgrade
      ; callee = Callee.Request.map_req callee ~f:upgrade
      }
    ;;

    let map_resp { caller; callee } ~upgrade ~downgrade =
      { caller = Caller.Request.map_resp caller ~f:upgrade
      ; callee = Callee.Request.map_resp callee ~f:downgrade
      }
    ;;

    let caller { caller; _ } = caller
    let callee { callee; _ } = callee
  end

  module Notification = struct
    type 'payload t =
      { caller : 'payload Caller.Notification.t
      ; callee : 'payload Callee.Notification.t
      }

    let singleton spec =
      { caller = Caller.Notification.singleton spec
      ; callee = Callee.Notification.singleton spec
      }
    ;;

    let add spec { caller; callee } =
      { caller = Caller.Notification.add spec caller
      ; callee = Callee.Notification.add spec callee
      }
    ;;

    let map_payload { caller; callee } ~upgrade ~downgrade =
      { caller = Caller.Notification.map_payload caller ~f:downgrade
      ; callee = Callee.Notification.map_payload callee ~f:upgrade
      }
    ;;

    let caller { caller; _ } = caller
    let callee { callee; _ } = callee
  end

  module Poll = struct
    type 'a t =
      { poll : (Id.t, 'a option) Request.t
      ; cancel : Id.t Notification.t
      ; caller : 'a Caller.Poll.t
      ; callee : 'a Callee.Poll.t
      }

    let singleton ~name ~version ~resp =
      let poll = Request.singleton (poll_spec ~name ~version ~resp) in
      let cancel = Notification.singleton (cancel_spec ~name) in
      let caller = Caller.Poll.singleton ~name ~version ~resp in
      let callee = Callee.Poll.singleton ~name ~version ~resp in
      { poll; cancel; caller; callee }
    ;;

    let add { poll; cancel; caller; callee } ~name ~version ~resp =
      let poll = Request.add (poll_spec ~name ~version ~resp) poll in
      let cancel_spec = cancel_spec ~name in
      let cancel_desc = Spec.Notification.description cancel_spec in
      let cancel =
        if Description.Map.mem (Notification.callee cancel) cancel_desc
        then cancel
        else Notification.add cancel_spec cancel
      in
      let caller = Caller.Poll.add caller ~name ~version ~resp in
      let callee = Callee.Poll.add callee ~name ~version ~resp in
      { poll; cancel; caller; callee }
    ;;

    let map_resp { poll; cancel; caller; callee } ~upgrade ~downgrade =
      { poll =
          Request.map_resp
            poll
            ~upgrade:(Option.map ~f:upgrade)
            ~downgrade:(Option.map ~f:downgrade)
      ; cancel
      ; caller = Caller.Poll.map_resp caller ~f:upgrade
      ; callee = Callee.Poll.map_resp callee ~f:downgrade
      }
    ;;

    let caller { caller; _ } = caller
    let callee { callee; _ } = callee
    let poll { poll; _ } = poll
    let cancel { cancel; _ } = cancel
  end
end

module Compatibility_error = struct
  type t =
    | Duplicate_callee_rpcs of Description.t list
    | Conflicting_caller_shapes of
        { description : Description.t
        ; shape1 : Shape.t
        ; shape2 : Shape.t
        }
    | No_common_rpc of
        { caller : Description.t list
        ; callee : Description.t list
        }
    | Shape_mismatch of
        { description : Description.t
        ; caller_shape : Shape.t
        ; callee_shape : Shape.t
        }

  let repr =
    Repr.variant
      "Decl.Compatibility_error"
      [ Repr.case "Duplicate_callee_rpcs" (Repr.list Description.repr) ~proj:(function
          | Duplicate_callee_rpcs dups -> Some dups
          | Conflicting_caller_shapes _ | No_common_rpc _ | Shape_mismatch _ -> None)
      ; Repr.case
          "Conflicting_caller_shapes"
          (Repr.record
             "Conflicting_caller_shapes"
             [ Repr.field "description" Description.repr ~get:(fun (d, _, _) -> d)
             ; Repr.field "shape1" Shape.repr ~get:(fun (_, s1, _) -> s1)
             ; Repr.field "shape2" Shape.repr ~get:(fun (_, _, s2) -> s2)
             ])
          ~proj:(function
            | Conflicting_caller_shapes { description; shape1; shape2 } ->
              Some (description, shape1, shape2)
            | Duplicate_callee_rpcs _ | No_common_rpc _ | Shape_mismatch _ -> None)
      ; Repr.case
          "No_common_rpc"
          (Repr.record
             "No_common_rpc"
             [ Repr.field "caller" (Repr.list Description.repr) ~get:fst
             ; Repr.field "callee" (Repr.list Description.repr) ~get:snd
             ])
          ~proj:(function
            | No_common_rpc { caller; callee } -> Some (caller, callee)
            | Duplicate_callee_rpcs _ | Conflicting_caller_shapes _ | Shape_mismatch _ ->
              None)
      ; Repr.case
          "Shape_mismatch"
          (Repr.record
             "Shape_mismatch"
             [ Repr.field "description" Description.repr ~get:(fun (d, _, _) -> d)
             ; Repr.field "caller_shape" Shape.repr ~get:(fun (_, c, _) -> c)
             ; Repr.field "callee_shape" Shape.repr ~get:(fun (_, _, s) -> s)
             ])
          ~proj:(function
            | Shape_mismatch { description; caller_shape; callee_shape } ->
              Some (description, caller_shape, callee_shape)
            | Duplicate_callee_rpcs _ | Conflicting_caller_shapes _ | No_common_rpc _ ->
              None)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr
end

let group_versions descriptions =
  List.fold_left
    descriptions
    ~init:Method.Name.Map.empty
    ~f:(fun acc { Description.method_; version } ->
      Method.Name.Map.update acc method_ ~f:(function
        | None -> Some (Method.Version.Set.singleton version)
        | Some versions -> Some (Method.Version.Set.add versions version)))
;;

let validate_caller_shapes caller_list =
  List.fold_left
    caller_list
    ~init:(Ok Description.Map.empty)
    ~f:(fun acc (description, shape) ->
      match acc with
      | Error _ as err -> err
      | Ok map ->
        (match Description.Map.find map description with
         | None -> Ok (Description.Map.set map description shape)
         | Some existing ->
           if Shape.equal existing shape
           then Ok map
           else
             Error
               (Compatibility_error.Conflicting_caller_shapes
                  { description; shape1 = existing; shape2 = shape })))
;;

let check_all_common_shapes ~caller_list ~callee_map =
  List.fold_left caller_list ~init:(Ok ()) ~f:(fun acc (description, caller_shape) ->
    match acc with
    | Error _ as err -> err
    | Ok () ->
      (match Description.Map.find callee_map description with
       | None -> Ok ()
       | Some callee_shape ->
         if Shape.equal caller_shape callee_shape
         then Ok ()
         else
           Error
             (Compatibility_error.Shape_mismatch
                { description; caller_shape; callee_shape })))
;;

let select_common_menu ~caller_descs ~callee_descs =
  let local_versions = group_versions callee_descs in
  let remote_versions =
    group_versions caller_descs
    |> Method.Name.Map.to_list_map ~f:(fun name versions ->
      name, Method.Version.Set.to_list versions)
  in
  match Menu.select_common ~local_versions ~remote_versions with
  | Ok menu -> menu
  | Error method_ ->
    Code_error.raise
      "check_compatibility: unexpected duplicate method"
      [ "method", Method.Name.to_dyn method_ ]
;;

let check_shapes_compatibility ~caller_shapes ~callee_shapes =
  let open Result.O in
  let* callee_shapes =
    match callee_shapes with
    | Ok s -> Ok s
    | Error dups -> Error (Compatibility_error.Duplicate_callee_rpcs dups)
  in
  let caller_list = Nonempty_list.to_list caller_shapes in
  let* (_ : Shape.t Description.Map.t) = validate_caller_shapes caller_list in
  let callee_map = Description.Map.of_list_exn callee_shapes in
  let* () = check_all_common_shapes ~caller_list ~callee_map in
  let caller_descs = List.map caller_list ~f:fst in
  let callee_descs = List.map callee_shapes ~f:fst in
  match select_common_menu ~caller_descs ~callee_descs with
  | None ->
    Error
      (Compatibility_error.No_common_rpc { caller = caller_descs; callee = callee_descs })
  | Some menu ->
    (match List.find caller_list ~f:(fun (desc, _) -> menu_matches menu desc) with
     | Some (description, _) -> Ok description
     | None ->
       Code_error.raise
         "check_compatibility: common menu has no matching caller strategy"
         [ "caller", Dyn.list Description.to_dyn caller_descs ])
;;

let check_request_compatibility ~caller ~callee =
  check_shapes_compatibility
    ~caller_shapes:(Caller.Request.shapes caller)
    ~callee_shapes:(Callee.Request.shapes callee)
;;

let check_notification_compatibility ~caller ~callee =
  check_shapes_compatibility
    ~caller_shapes:(Caller.Notification.shapes caller)
    ~callee_shapes:(Callee.Notification.shapes callee)
;;

let check_poll_compatibility ~caller ~callee =
  let open Result.O in
  let* poll_callee_shapes =
    match Callee.Request.shapes (Callee.Poll.poll callee) with
    | Ok s -> Ok s
    | Error dups -> Error (Compatibility_error.Duplicate_callee_rpcs dups)
  in
  let* cancel_callee_shapes =
    match Callee.Notification.shapes (Callee.Poll.cancel callee) with
    | Ok s -> Ok s
    | Error dups -> Error (Compatibility_error.Duplicate_callee_rpcs dups)
  in
  let poll_caller_list =
    Nonempty_list.to_list (Caller.Request.shapes (Caller.Poll.poll caller))
  in
  let cancel_caller_list =
    Nonempty_list.to_list (Caller.Notification.shapes (Caller.Poll.cancel caller))
  in
  let* (_ : Shape.t Description.Map.t) = validate_caller_shapes poll_caller_list in
  let* (_ : Shape.t Description.Map.t) = validate_caller_shapes cancel_caller_list in
  let* () =
    check_all_common_shapes
      ~caller_list:poll_caller_list
      ~callee_map:(Description.Map.of_list_exn poll_callee_shapes)
  in
  let* () =
    check_all_common_shapes
      ~caller_list:cancel_caller_list
      ~callee_map:(Description.Map.of_list_exn cancel_callee_shapes)
  in
  let poll_caller_descs = List.map poll_caller_list ~f:fst in
  let poll_callee_descs = List.map poll_callee_shapes ~f:fst in
  let cancel_caller_descs = List.map cancel_caller_list ~f:fst in
  let cancel_callee_descs = List.map cancel_callee_shapes ~f:fst in
  match
    select_common_menu
      ~caller_descs:(poll_caller_descs @ cancel_caller_descs)
      ~callee_descs:(poll_callee_descs @ cancel_callee_descs)
  with
  | None ->
    Error
      (Compatibility_error.No_common_rpc
         { caller = poll_caller_descs; callee = poll_callee_descs })
  | Some menu ->
    (match
       List.find (Nonempty_list.to_list caller) ~f:(fun { Caller.Poll.poll; cancel } ->
         menu_matches menu (Caller.Request.strategy_desc poll)
         && menu_matches menu (Caller.Notification.strategy_desc cancel))
     with
     | Some { Caller.Poll.poll; cancel } ->
       Ok (Caller.Request.strategy_desc poll, Caller.Notification.strategy_desc cancel)
     | None ->
       if
         List.exists (Nonempty_list.to_list caller) ~f:(fun { Caller.Poll.poll; _ } ->
           menu_matches menu (Caller.Request.strategy_desc poll))
       then
         Error
           (Compatibility_error.No_common_rpc
              { caller = cancel_caller_descs; callee = cancel_callee_descs })
       else
         Error
           (Compatibility_error.No_common_rpc
              { caller = poll_caller_descs; callee = poll_callee_descs }))
;;
