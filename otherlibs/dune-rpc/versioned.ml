open Import
open Types

module Staged = struct
  type ('req, 'resp) request =
    { encode_req : 'req -> Call.t
    ; decode_resp : Csexp.t -> ('resp, Response.Error.t) result
    }

  type 'payload notification = { encode : 'payload -> Call.t }
end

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

let declared_versions (known_versions, _table) method_ =
  Method.Name.Map.find known_versions method_
  |> Option.value ~default:Method.Version.Set.empty
;;

let merge_generations ~method_ ~existing ~prior generations =
  let init = Option.value prior ~default:Method.Version.Map.empty in
  let all_generations, duplicate_generations =
    List.fold_left
      generations
      ~init:(init, Method.Version.Set.empty)
      ~f:(fun (acc, dups) (n, gen) ->
        if Method.Version.Set.mem existing n
        then acc, Method.Version.Set.add dups n
        else (
          match Method.Version.Map.add acc n gen with
          | Error _ -> acc, Method.Version.Set.add dups n
          | Ok acc' -> acc', dups))
  in
  if Method.Version.Set.is_empty duplicate_generations
  then all_generations
  else
    Code_error.raise
      "attempted to register duplicate generations for RPC method"
      [ "method", Method.Name.to_dyn method_
      ; "duplicated", Method.Version.Set.to_dyn duplicate_generations
      ]
;;

let declare_in (known_versions, table) ~method_ ~key ~generations =
  let existing = declared_versions (known_versions, table) method_ in
  let prior = Univ_map.find table key in
  let all_generations = merge_generations ~method_ ~existing ~prior generations in
  let versions =
    List.fold_left generations ~init:existing ~f:(fun acc (n, _) ->
      Method.Version.Set.add acc n)
  in
  ( Method.Name.Map.set known_versions method_ versions
  , Univ_map.set table key all_generations )
;;

let version_error ~method_ message =
  let name = Method.Name.to_string method_ in
  let payload = Sexp.record [ "method", Atom name ] in
  Error (Version_error.create ~message ~payload ())
;;

let lookup_version ~menu ~method_ ~verb generations =
  match generations, Menu.find menu method_ with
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

let lookup_declared_version ~menu ~method_ ~key (known_keys, table) =
  match Univ_map.find table key, Menu.find menu method_ with
  | None, _ -> version_error ~method_ "invalid method"
  | _, None -> version_error ~method_ "remote and local have no common version for method"
  | Some versions, Some version ->
    (match Method.Version.Map.find versions version with
     | Some x -> Ok x
     | None ->
       let known = declared_versions (known_keys, table) method_ in
       if Method.Version.Set.mem known version
       then version_error ~method_ "remote and local have no common version for method"
       else
         raise_version_bug
           ~method_
           ~selected:version
           ~verb:"undeclared"
           ~known:(Method.Version.Set.to_list known))
;;

module Make (Fiber : sig
    type 'a t

    val return : 'a -> 'a t

    module O : sig
      val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
    end
  end) =
struct
  (* A [('req, 'resp) Decl.Generation.t] contains the information necessary to
     convert from a [Csexp.t] to a ['req]. The [_handler] packings are to
     enable storing the callbacks in a homogeneous data structure (namely, the
     [Method.Name.Table.t]). It's alright to erase these types, because these
     callbacks are intended to be used by the receiving endpoint, which only
     sees a [Csexp.t], and we only discover the correct type to deserialize to
     at runtime. *)
  type 's r_handler =
    | R :
        ('s -> Id.t -> 'req -> 'resp Fiber.t) * ('req, 'resp) Decl.Generation.t
        -> 's r_handler

  type 's n_handler =
    | N :
        ('s -> 'payload -> unit Fiber.t) * ('payload, unit) Decl.Generation.t
        -> 's n_handler

  (* The declarations and implementations serve dual purposes with dual
     requirements.

     When storing implementations, we erase the type of the callback, because
     we cannot know what type to deserialize to until runtime, and so all that
     matters is whether some handler with the correct type exists.

     On the other hand, declarations must keep some type information in an
     externally-retrievable way. This is because when invoking an RPC of type
     [('req, 'resp)], we are *given* a value of type ['req], so the object
     being stored in the map cannot have its type erased. Instead, we use a
     [Univ_map] (with the key being stored in the [Decl.t]) so we can retrieve
     a correctly-typed [Generation.t] mapping later.

     However, unlike a string table, the use of a [Univ_map.t] means that we
     cannot examine the map alone to get a list of all declared procedures and
     versions. This is bad, because we need that information to perform
     version negotiation for the session. To resolve this, we also keep a
     mapping of all known keys and their associated method names, which we use
     to construct the initial version menu, then discard. *)
  type 'state snapshot =
    { declared_requests : Method.Version.Set.t Method.Name.Map.t * Univ_map.t
    ; declared_notifications : Method.Version.Set.t Method.Name.Map.t * Univ_map.t
    ; implemented_requests : 'state r_handler Method.Version.Map.t Method.Name.Map.t
    ; implemented_notifications : 'state n_handler Method.Version.Map.t Method.Name.Map.t
    }

  type 'state builder =
    { mutable declared_requests : Method.Version.Set.t Method.Name.Map.t * Univ_map.t
    ; mutable declared_notifications : Method.Version.Set.t Method.Name.Map.t * Univ_map.t
    ; mutable implemented_requests :
        'state r_handler Method.Version.Map.t Method.Name.Map.t
    ; mutable implemented_notifications :
        'state n_handler Method.Version.Map.t Method.Name.Map.t
    }

  module Handler = struct
    type 'state t =
      { menu : Menu.t
      ; snapshot : 'state snapshot
      }

    let code_error ~message exn =
      let payload = Sexp.Atom (Printexc.to_string exn) in
      Error (Response.Error.create ~message ~kind:Code_error ~payload ())
    ;;

    let handle_request
          { menu; snapshot = { implemented_requests; _ } }
          state
          (id, { Call.method_; params })
      =
      match
        Method.Name.Map.find implemented_requests method_
        |> lookup_version ~menu ~method_ ~verb:"unimplemented"
      with
      | Error e -> Fiber.return (Error (Version_error.to_response_error e))
      | Ok (R (f, T gen)) ->
        (match
           match Conv.of_sexp gen.req params with
           | Error e -> Error (Response.Error.of_conv e)
           | Ok req -> Ok (gen.upgrade_req req)
         with
         | Error _ as err -> Fiber.return err
         | exception Response.Error.E err -> Fiber.return (Error err)
         | exception e -> Fiber.return (code_error ~message:"Unable to decode request" e)
         | Ok req ->
           let open Fiber.O in
           let+ resp = f state id req in
           (match Conv.to_sexp gen.resp (gen.downgrade_resp resp) with
            | resp -> Ok resp
            | exception Response.Error.E err -> Error err
            | exception e -> code_error ~message:"Unable to encode response" e))
    ;;

    let handle_notification
          { menu; snapshot = { implemented_notifications; _ } }
          state
          { Call.method_; params }
      =
      match
        Method.Name.Map.find implemented_notifications method_
        |> lookup_version ~menu ~method_ ~verb:"unimplemented"
      with
      | Error e -> Fiber.return (Error (Version_error.to_response_error e))
      | Ok (N (f, T gen)) ->
        (match
           match Conv.of_sexp gen.req params with
           | Error e -> Error (Response.Error.of_conv e)
           | Ok req -> Ok (gen.upgrade_req req)
         with
         | Error _ as err -> Fiber.return err
         | exception Response.Error.E err -> Fiber.return (Error err)
         | exception e ->
           Fiber.return (code_error ~message:"Unable to decode notification" e)
         | Ok req ->
           let open Fiber.O in
           let+ () = f state req in
           Ok ())
    ;;

    let prepare_request
          (type a b)
          { menu; snapshot = { declared_requests; _ } }
          ({ Decl.method_; key } : (a, b) Decl.Request.witness)
      : ((a, b) Staged.request, Version_error.t) result
      =
      match lookup_declared_version ~menu ~method_ ~key declared_requests with
      | Error _ as e -> e
      | Ok (T gen) ->
        let encode_req (req : a) =
          { Call.method_; params = Conv.to_sexp gen.req (gen.downgrade_req req) }
        in
        let decode_resp sexp =
          match Conv.of_sexp gen.resp sexp with
          | Ok resp -> Ok (gen.upgrade_resp resp)
          | Error e -> Error (Response.Error.of_conv e)
        in
        Ok { Staged.encode_req; decode_resp }
    ;;

    let prepare_notification
          (type a)
          { menu; snapshot = { declared_notifications; _ } }
          ({ Decl.method_; key } : a Decl.Notification.witness)
      : (a Staged.notification, Version_error.t) result
      =
      match lookup_declared_version ~menu ~method_ ~key declared_notifications with
      | Error _ as e -> e
      | Ok (T gen) ->
        let encode (req : a) =
          { Call.method_; params = Conv.to_sexp gen.req (gen.downgrade_req req) }
        in
        Ok { Staged.encode }
    ;;
  end

  module Builder = struct
    type 'state t = 'state builder

    type nonrec registered_procedures = registered_procedures =
      { requests : (Method.Name.t * Method.Version.t list) list
      ; notifications : (Method.Name.t * Method.Version.t list) list
      }

    let registered_procedures_by_kind
          { declared_requests = declared_request_versions, _
          ; declared_notifications = declared_notification_versions, _
          ; implemented_requests
          ; implemented_notifications
          }
      =
      let normalize entries =
        List.sort entries ~compare:(fun (a, _) (b, _) ->
          String.compare (Method.Name.to_string a) (Method.Name.to_string b))
      in
      let batch_declarations declared_versions =
        Method.Name.Map.to_list_map declared_versions ~f:(fun name versions ->
          name, Method.Version.Set.to_list versions)
      in
      let declared_requests = batch_declarations declared_request_versions in
      let declared_notifications = batch_declarations declared_notification_versions in
      let batch_implementations map =
        Method.Name.Map.to_list_map map ~f:(fun name listing ->
          name, Method.Version.Map.keys listing)
      in
      let implemented_requests = batch_implementations implemented_requests in
      let implemented_notifications = batch_implementations implemented_notifications in
      { requests = normalize (declared_requests @ implemented_requests)
      ; notifications = normalize (declared_notifications @ implemented_notifications)
      }
    ;;

    let registered_procedures t =
      let { requests; notifications } = registered_procedures_by_kind t in
      requests @ notifications
    ;;

    let create () =
      let declared_requests = Method.Name.Map.empty, Univ_map.empty in
      let declared_notifications = Method.Name.Map.empty, Univ_map.empty in
      let implemented_requests = Method.Name.Map.empty in
      let implemented_notifications = Method.Name.Map.empty in
      { declared_requests
      ; declared_notifications
      ; implemented_requests
      ; implemented_notifications
      }
    ;;

    let copy
          { declared_requests
          ; declared_notifications
          ; implemented_requests
          ; implemented_notifications
          }
      =
      { declared_requests
      ; declared_notifications
      ; implemented_requests
      ; implemented_notifications
      }
    ;;

    let has_request
          { declared_requests = declared_request_versions, _; implemented_requests; _ }
          method_
      =
      Method.Name.Map.mem declared_request_versions method_
      || Method.Name.Map.mem implemented_requests method_
    ;;

    let has_notification
          { declared_notifications = declared_notification_versions, _
          ; implemented_notifications
          ; _
          }
          method_
      =
      Method.Name.Map.mem declared_notification_versions method_
      || Method.Name.Map.mem implemented_notifications method_
    ;;

    let declare_request
          t
          ({ Decl.Request.decl = { method_; key }; generations } : _ Decl.request)
      =
      if has_notification t method_ then raise_request_and_notification method_;
      if Method.Name.Map.mem t.implemented_requests method_
      then raise_declared_and_implemented method_;
      t.declared_requests <- declare_in t.declared_requests ~method_ ~key ~generations
    ;;

    let declare_notification
          t
          ({ Decl.Notification.decl = { method_; key }; generations } :
            _ Decl.notification)
      =
      if has_request t method_ then raise_request_and_notification method_;
      if Method.Name.Map.mem t.implemented_notifications method_
      then raise_declared_and_implemented method_;
      t.declared_notifications
      <- declare_in t.declared_notifications ~method_ ~key ~generations
    ;;

    let implement_in ~declared_keys ~implemented ~method_ generations ~wrap =
      if Method.Name.Map.mem declared_keys method_
      then raise_declared_and_implemented method_;
      let prior = Method.Name.Map.find implemented method_ in
      let generations = List.map generations ~f:(fun (n, gen) -> n, wrap gen) in
      Method.Name.Map.set
        implemented
        method_
        (merge_generations ~method_ ~existing:Method.Version.Set.empty ~prior generations)
    ;;

    let implement_request_with_id
          t
          ({ Decl.Request.decl = { method_; key = _ }; generations } : _ Decl.request)
          f
      =
      if has_notification t method_ then raise_request_and_notification method_;
      let declared_keys, _ = t.declared_requests in
      t.implemented_requests
      <- implement_in
           ~declared_keys
           ~implemented:t.implemented_requests
           ~method_
           generations
           ~wrap:(fun gen -> R (f, gen))
    ;;

    let implement_request t proc f =
      implement_request_with_id t proc (fun state _id req -> f state req)
    ;;

    let implement_notification
          t
          ({ Decl.Notification.decl = { method_; key = _ }; generations } :
            _ Decl.notification)
          f
      =
      if has_request t method_ then raise_request_and_notification method_;
      let declared_keys, _ = t.declared_notifications in
      t.implemented_notifications
      <- implement_in
           ~declared_keys
           ~implemented:t.implemented_notifications
           ~method_
           generations
           ~wrap:(fun gen -> N (f, gen))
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
      let snapshot : _ snapshot =
        { declared_requests
        ; declared_notifications
        ; implemented_requests
        ; implemented_notifications
        }
      in
      { Handler.menu; snapshot }
    ;;
  end
end
