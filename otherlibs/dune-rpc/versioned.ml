open Import
open Types

type registered_procedures =
  { requests : (Method.Name.t * Method.Version.t list) list
  ; notifications : (Method.Name.t * Method.Version.t list) list
  }

let raise_version_bug ~method_ ~selected ~verb ~known =
  Code_error.raise
    "bug with version negotiation; selected bad method version"
    [ "message", Dyn.String ("version is " ^ verb)
    ; "method", Method.Name.to_dyn method_
    ; "implemented versions", Dyn.list Dyn.int known
    ; "selected version", Dyn.Int selected
    ]
;;

let raise_declared_and_implemented method_ =
  Code_error.raise
    "attempted to implement and declare method"
    [ "method", Method.Name.to_dyn method_ ]
;;

let raise_request_and_notification method_ =
  Code_error.raise
    "attempted to register method as both request and notification"
    [ "method", Method.Name.to_dyn method_ ]
;;

let raise_duplicate_versions ~method_ duplicated =
  Code_error.raise
    "attempted to register duplicate generations for RPC method"
    [ "method", Method.Name.to_dyn method_
    ; "duplicated", Method.Version.Set.to_dyn duplicated
    ]
;;

let raise_conflicting_shapes ~desc ~existing ~added =
  Code_error.raise
    "conflicting wire shapes for declared RPC method"
    [ "description", Decl.Description.to_dyn desc
    ; "existing", Decl.Shape.to_dyn existing
    ; "added", Decl.Shape.to_dyn added
    ]
;;

type declared_table = Decl.Shape.t Method.Version.Map.t Method.Name.Map.t

let merge_versions ~method_ ~prior versions =
  let init = Option.value prior ~default:Method.Version.Map.empty in
  let all_versions, duplicates =
    List.fold_left
      versions
      ~init:(init, Method.Version.Set.empty)
      ~f:(fun (acc, dups) (n, entry) ->
        match Method.Version.Map.add acc n entry with
        | Error _ -> acc, Method.Version.Set.add dups n
        | Ok acc' -> acc', dups)
  in
  if Method.Version.Set.is_empty duplicates
  then all_versions
  else raise_duplicate_versions ~method_ duplicates
;;

let declare_caller_shapes (declared : declared_table) caller_shapes =
  List.fold_left
    (Nonempty_list.to_list caller_shapes)
    ~init:declared
    ~f:(fun acc (({ Decl.Description.method_; version } as desc), shape) ->
      Method.Name.Map.update acc method_ ~f:(function
        | None -> Some (Method.Version.Map.singleton version shape)
        | Some versions ->
          (match Method.Version.Map.find versions version with
           | Some existing ->
             if Decl.Shape.equal existing shape
             then Some versions
             else raise_conflicting_shapes ~desc ~existing ~added:shape
           | None -> Some (Method.Version.Map.set versions version shape))))
;;

let version_error ~method_ message =
  let name = Method.Name.to_string method_ in
  let payload = Sexp.record [ "method", Atom name ] in
  Error (Version_error.create ~message ~payload ())
;;

let lookup_version ~menu ~method_ ~verb versions =
  match versions, Menu.find menu method_ with
  | None, _ -> version_error ~method_ "invalid method"
  | _, None -> version_error ~method_ "remote and local have no common version for method"
  | Some versions, Some version ->
    (match Method.Version.Map.find versions version with
     | Some x -> Ok x
     | None ->
       (* CR-soon rgrinberg: we should still report something to the caller
          about this *)
       raise_version_bug
         ~method_
         ~selected:version
         ~verb
         ~known:(Method.Version.Map.keys versions))
;;

let validate_caller_against_declared ~menu ~(declared : declared_table) ~shapes =
  let shape_list = Nonempty_list.to_list shapes in
  let any_declared =
    List.exists shape_list ~f:(fun ({ Decl.Description.method_; _ }, _) ->
      Method.Name.Map.mem declared method_)
  in
  if not any_declared
  then (
    let { Decl.Description.method_; _ }, _ = Nonempty_list.hd shapes in
    version_error ~method_ "invalid method")
  else (
    List.iter
      shape_list
      ~f:(fun (({ Decl.Description.method_; version } as desc), shape) ->
        match Method.Name.Map.find declared method_ with
        | None -> ()
        | Some known ->
          (match Menu.find menu method_ with
           | None -> ()
           | Some selected ->
             (match Method.Version.Map.find known selected with
              | None ->
                raise_version_bug
                  ~method_
                  ~selected
                  ~verb:"undeclared"
                  ~known:(Method.Version.Map.keys known)
              | Some existing ->
                if Int.equal selected version && not (Decl.Shape.equal existing shape)
                then raise_conflicting_shapes ~desc ~existing ~added:shape)));
    Ok ())
;;

let group_callee_entries entries =
  List.fold_left
    entries
    ~init:Method.Name.Map.empty
    ~f:(fun acc ({ Decl.Description.method_; version }, entry) ->
      Method.Name.Map.update acc method_ ~f:(function
        | None -> Some [ version, entry ]
        | Some rest -> Some ((version, entry) :: rest)))
;;

module Make (Fiber : sig
    type 'a t

    val return : 'a -> 'a t

    module O : sig
      val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
    end
  end) =
struct
  type 's r_handler = 's -> Id.t -> Csexp.t -> Response.t Fiber.t
  type 's n_handler = 's -> Csexp.t -> (unit, Response.Error.t) result Fiber.t

  type 'state snapshot =
    { declared_requests : declared_table
    ; declared_notifications : declared_table
    ; implemented_requests : 'state r_handler Method.Version.Map.t Method.Name.Map.t
    ; implemented_notifications : 'state n_handler Method.Version.Map.t Method.Name.Map.t
    }

  type 'state builder =
    { mutable declared_requests : declared_table
    ; mutable declared_notifications : declared_table
    ; mutable implemented_requests :
        'state r_handler Method.Version.Map.t Method.Name.Map.t
    ; mutable implemented_notifications :
        'state n_handler Method.Version.Map.t Method.Name.Map.t
    }

  module Handler = struct
    type 'state t =
      { menu : Menu.t
      ; declared_request_menu : Menu.t
      ; declared_notification_menu : Menu.t
      ; snapshot : 'state snapshot
      }

    let menu { menu; _ } = menu

    let handle_request
          { menu; snapshot = { implemented_requests; _ }; _ }
          state
          (id, { Call.method_; params })
      =
      match
        Method.Name.Map.find implemented_requests method_
        |> lookup_version ~menu ~method_ ~verb:"unimplemented"
      with
      | Error e -> Fiber.return (Error (Version_error.to_response_error e))
      | Ok handler -> handler state id params
    ;;

    let handle_notification
          { menu; snapshot = { implemented_notifications; _ }; _ }
          state
          { Call.method_; params }
      =
      match
        Method.Name.Map.find implemented_notifications method_
        |> lookup_version ~menu ~method_ ~verb:"unimplemented"
      with
      | Error e -> Fiber.return (Error (Version_error.to_response_error e))
      | Ok handler -> handler state params
    ;;

    let prepare_request
          { menu; declared_request_menu; snapshot = { declared_requests; _ }; _ }
          caller
      =
      let open Result.O in
      let* () =
        validate_caller_against_declared
          ~menu
          ~declared:declared_requests
          ~shapes:(Decl.Caller.Request.shapes caller)
      in
      Decl.Caller.Request.prepare caller declared_request_menu
    ;;

    let prepare_notification
          { menu
          ; declared_notification_menu
          ; snapshot = { declared_notifications; _ }
          ; _
          }
          caller
      =
      let open Result.O in
      let* () =
        validate_caller_against_declared
          ~menu
          ~declared:declared_notifications
          ~shapes:(Decl.Caller.Notification.shapes caller)
      in
      Decl.Caller.Notification.prepare caller declared_notification_menu
    ;;

    let prepare_poll
          { menu
          ; declared_request_menu
          ; declared_notification_menu
          ; snapshot = { declared_requests; declared_notifications; _ }
          }
          caller
      =
      let open Result.O in
      let* () =
        validate_caller_against_declared
          ~menu
          ~declared:declared_requests
          ~shapes:(Decl.Caller.Request.shapes (Decl.Caller.Poll.poll caller))
      in
      let* () =
        validate_caller_against_declared
          ~menu
          ~declared:declared_notifications
          ~shapes:(Decl.Caller.Notification.shapes (Decl.Caller.Poll.cancel caller))
      in
      Decl.Caller.Poll.prepare
        caller
        ~poll_menu:declared_request_menu
        ~cancel_menu:declared_notification_menu
    ;;
  end

  module Builder = struct
    type 'state t = 'state builder

    type nonrec registered_procedures = registered_procedures =
      { requests : (Method.Name.t * Method.Version.t list) list
      ; notifications : (Method.Name.t * Method.Version.t list) list
      }

    let registered_procedures_by_kind
          { declared_requests
          ; declared_notifications
          ; implemented_requests
          ; implemented_notifications
          }
      =
      let normalize entries =
        List.sort entries ~compare:(fun (a, _) (b, _) ->
          String.compare (Method.Name.to_string a) (Method.Name.to_string b))
      in
      let to_list map =
        Method.Name.Map.to_list_map map ~f:(fun name listing ->
          name, Method.Version.Map.keys listing)
      in
      { requests = normalize (to_list declared_requests @ to_list implemented_requests)
      ; notifications =
          normalize (to_list declared_notifications @ to_list implemented_notifications)
      }
    ;;

    let registered_procedures t =
      let { requests; notifications } = registered_procedures_by_kind t in
      requests @ notifications
    ;;

    let create () =
      { declared_requests = Method.Name.Map.empty
      ; declared_notifications = Method.Name.Map.empty
      ; implemented_requests = Method.Name.Map.empty
      ; implemented_notifications = Method.Name.Map.empty
      }
    ;;

    let copy
          ({ declared_requests
           ; declared_notifications
           ; implemented_requests
           ; implemented_notifications
           } :
            _ t)
      =
      { declared_requests
      ; declared_notifications
      ; implemented_requests
      ; implemented_notifications
      }
    ;;

    let has_request ({ declared_requests; implemented_requests; _ } : _ t) method_ =
      Method.Name.Map.mem declared_requests method_
      || Method.Name.Map.mem implemented_requests method_
    ;;

    let has_notification
          ({ declared_notifications; implemented_notifications; _ } : _ t)
          method_
      =
      Method.Name.Map.mem declared_notifications method_
      || Method.Name.Map.mem implemented_notifications method_
    ;;

    let declare_request t caller =
      let { declared_requests; implemented_requests; _ } = t in
      let shapes = Decl.Caller.Request.shapes caller in
      Nonempty_list.iter shapes ~f:(fun ({ Decl.Description.method_; _ }, _) ->
        if has_notification t method_ then raise_request_and_notification method_;
        if Method.Name.Map.mem implemented_requests method_
        then raise_declared_and_implemented method_);
      t.declared_requests <- declare_caller_shapes declared_requests shapes
    ;;

    let declare_notification t caller =
      let { declared_notifications; implemented_notifications; _ } = t in
      let shapes = Decl.Caller.Notification.shapes caller in
      Nonempty_list.iter shapes ~f:(fun ({ Decl.Description.method_; _ }, _) ->
        if has_request t method_ then raise_request_and_notification method_;
        if Method.Name.Map.mem implemented_notifications method_
        then raise_declared_and_implemented method_);
      t.declared_notifications <- declare_caller_shapes declared_notifications shapes
    ;;

    let implement_grouped ~declared ~implemented ~by_method ~wrap =
      Method.Name.Map.foldi by_method ~init:implemented ~f:(fun method_ entries acc ->
        if Method.Name.Map.mem declared method_
        then raise_declared_and_implemented method_;
        let prior = Method.Name.Map.find acc method_ in
        let versions = List.map entries ~f:(fun (v, e) -> v, wrap e) in
        Method.Name.Map.set acc method_ (merge_versions ~method_ ~prior versions))
    ;;

    let implement_request_with_id t callee f =
      let entries = Decl.Callee.Request.handlers_exn callee in
      List.iter entries ~f:(fun ({ Decl.Description.method_; _ }, _) ->
        if has_notification t method_ then raise_request_and_notification method_);
      let { declared_requests; implemented_requests; _ } = t in
      let by_method = group_callee_entries entries in
      t.implemented_requests
      <- implement_grouped
           ~declared:declared_requests
           ~implemented:implemented_requests
           ~by_method
           ~wrap:(fun { Decl.Callee.Request.decode_req; encode_resp } state id params ->
             match decode_req params with
             | Error e -> Fiber.return (Error e)
             | Ok req ->
               let open Fiber.O in
               let+ resp = f state id req in
               encode_resp resp)
    ;;

    let implement_request t callee f =
      implement_request_with_id t callee (fun state _id req -> f state req)
    ;;

    let implement_notification t callee f =
      let entries = Decl.Callee.Notification.handlers_exn callee in
      List.iter entries ~f:(fun ({ Decl.Description.method_; _ }, _) ->
        if has_request t method_ then raise_request_and_notification method_);
      let { declared_notifications; implemented_notifications; _ } = t in
      let by_method = group_callee_entries entries in
      t.implemented_notifications
      <- implement_grouped
           ~declared:declared_notifications
           ~implemented:implemented_notifications
           ~by_method
           ~wrap:(fun decode_payload state params ->
             match decode_payload params with
             | Error e -> Fiber.return (Error e)
             | Ok payload ->
               let open Fiber.O in
               let+ () = f state payload in
               Ok ())
    ;;

    let to_handler
          ({ declared_requests
           ; declared_notifications
           ; implemented_requests
           ; implemented_notifications
           } :
            _ t)
          ~menu
      =
      let declared_request_menu =
        Menu.filter_methods menu ~f:(Method.Name.Map.mem declared_requests)
      in
      let declared_notification_menu =
        Menu.filter_methods menu ~f:(Method.Name.Map.mem declared_notifications)
      in
      let snapshot : _ snapshot =
        { declared_requests
        ; declared_notifications
        ; implemented_requests
        ; implemented_notifications
        }
      in
      { Handler.menu; declared_request_menu; declared_notification_menu; snapshot }
    ;;
  end
end
