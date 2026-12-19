open Import
open Types
open Versioned_intf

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

(* Pack a universal map key. See below. We can afford to erase the type of
   the key, because we only care about the keyset of the stored generation
   listing. *)
type packed = T : 'a Method.Version.Map.t Univ_map.Key.t -> packed

let declared_versions (known_keys, table) method_ =
  match Method.Name.Map.find known_keys method_ with
  | None -> Method.Version.Set.empty
  | Some keys ->
    List.fold_left keys ~init:Method.Version.Set.empty ~f:(fun acc (T key) ->
      match Univ_map.find table key with
      | None -> acc
      | Some listing ->
        Method.Version.Map.foldi listing ~init:acc ~f:(fun version _ acc ->
          Method.Version.Set.add acc version))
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

let declare_in (known_keys, table) ~method_ ~key ~generations =
  let existing = declared_versions (known_keys, table) method_ in
  let prior = Univ_map.find table key in
  let all_generations = merge_generations ~method_ ~existing ~prior generations in
  let known_keys =
    match prior with
    | Some _ -> known_keys
    | None -> Method.Name.Map.add_multi known_keys method_ (T key)
  in
  known_keys, Univ_map.set table key all_generations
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
  type 'state builder =
    { mutable declared_requests : packed list Method.Name.Map.t * Univ_map.t
    ; mutable declared_notifications : packed list Method.Name.Map.t * Univ_map.t
    ; implemented_requests :
        (Method.Name.t, 'state r_handler Method.Version.Map.t) Table.t
    ; implemented_notifications :
        (Method.Name.t, 'state n_handler Method.Version.Map.t) Table.t
    }

  module Handler = struct
    type 'state t =
      { menu : Menu.t
      ; builder : 'state builder
      }

    let code_error ~message exn =
      let payload = Sexp.Atom (Printexc.to_string exn) in
      Error (Response.Error.create ~message ~kind:Code_error ~payload ())
    ;;

    let handle_request
          { menu; builder = { implemented_requests; _ } }
          state
          (id, { Call.method_; params })
      =
      match
        Table.find implemented_requests method_
        |> lookup_version ~menu ~method_ ~verb:"unimplemented"
      with
      | Error e -> Fiber.return (Error (Version_error.to_response_error e))
      | Ok (R (f, T gen)) ->
        (match Conv.of_sexp gen.req params with
         | Error e -> Fiber.return (Error (Response.Error.of_conv e))
         | Ok req ->
           let open Fiber.O in
           (match gen.upgrade_req req with
            | exception e ->
              Fiber.return (code_error ~message:"Unable to decode request" e)
            | req ->
              let+ resp = f state id req in
              (match gen.downgrade_resp resp with
               | resp -> Ok (Conv.to_sexp gen.resp resp)
               | exception e -> code_error ~message:"Unable to encode response" e)))
    ;;

    let handle_notification
          { menu; builder = { implemented_notifications; _ } }
          state
          { Call.method_; params }
      =
      match
        Table.find implemented_notifications method_
        |> lookup_version ~menu ~method_ ~verb:"unimplemented"
      with
      | Error e -> Fiber.return (Error (Version_error.to_response_error e))
      | Ok (N (f, T gen)) ->
        (match Conv.of_sexp gen.req params with
         | Error e -> Fiber.return (Error (Response.Error.of_conv e))
         | Ok req ->
           (match gen.upgrade_req req with
            | exception e ->
              Fiber.return (code_error ~message:"Unable to decode notification" e)
            | req ->
              let open Fiber.O in
              let+ () = f state req in
              Ok ()))
    ;;

    let prepare_request
          (type a b)
          { menu; builder = { declared_requests; _ } }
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
          { menu; builder = { declared_notifications; _ } }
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
          { declared_requests = declared_request_keys, declared_request_table
          ; declared_notifications =
              declared_notification_keys, declared_notification_table
          ; implemented_requests
          ; implemented_notifications
          }
      =
      let normalize entries =
        List.map entries ~f:(fun (name, gens) ->
          name, Int.Set.of_list gens |> Int.Set.to_list)
        |> List.sort ~compare:(fun (a, _) (b, _) ->
          String.compare (Method.Name.to_string a) (Method.Name.to_string b))
      in
      let batch_declarations which declared_keys declaration_table =
        Method.Name.Map.foldi declared_keys ~init:[] ~f:(fun name keys acc ->
          let generations =
            List.fold_left keys ~init:[] ~f:(fun acc (T key) ->
              match Univ_map.find declaration_table key with
              | Some listing -> Method.Version.Map.keys listing @ acc
              | None ->
                Code_error.raise
                  "versioning: method found in versioning table without actually being \
                   declared"
                  [ "method_", Method.Name.to_dyn name
                  ; "table", Dyn.String ("known_" ^ which ^ "_table")
                  ])
          in
          (name, generations) :: acc)
      in
      let declared_requests =
        batch_declarations "request" declared_request_keys declared_request_table
      in
      let declared_notifications =
        batch_declarations
          "notification"
          declared_notification_keys
          declared_notification_table
      in
      let batch_implementations table =
        Table.foldi table ~init:[] ~f:(fun name listing acc ->
          (name, Method.Version.Map.keys listing) :: acc)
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
      let implemented_requests = Table.create (module Method.Name) 16 in
      let implemented_notifications = Table.create (module Method.Name) 16 in
      { declared_requests
      ; declared_notifications
      ; implemented_requests
      ; implemented_notifications
      }
    ;;

    let has_request t method_ =
      Method.Name.Map.mem (fst t.declared_requests) method_
      || Table.mem t.implemented_requests method_
    ;;

    let has_notification t method_ =
      Method.Name.Map.mem (fst t.declared_notifications) method_
      || Table.mem t.implemented_notifications method_
    ;;

    let declare_request
          t
          ({ Decl.Request.decl = { method_; key }; generations } : _ Decl.request)
      =
      if has_notification t method_ then raise_request_and_notification method_;
      if Table.mem t.implemented_requests method_
      then raise_declared_and_implemented method_;
      t.declared_requests <- declare_in t.declared_requests ~method_ ~key ~generations
    ;;

    let declare_notification
          t
          ({ Decl.Notification.decl = { method_; key }; generations } :
            _ Decl.notification)
      =
      if has_request t method_ then raise_request_and_notification method_;
      if Table.mem t.implemented_notifications method_
      then raise_declared_and_implemented method_;
      t.declared_notifications
      <- declare_in t.declared_notifications ~method_ ~key ~generations
    ;;

    let implement_in ~declared_keys ~implemented ~method_ generations ~wrap =
      if Method.Name.Map.mem declared_keys method_
      then raise_declared_and_implemented method_;
      let prior = Table.find implemented method_ in
      let generations = List.map generations ~f:(fun (n, gen) -> n, wrap gen) in
      Table.set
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
      implement_in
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
      implement_in
        ~declared_keys
        ~implemented:t.implemented_notifications
        ~method_
        generations
        ~wrap:(fun gen -> N (f, gen))
    ;;

    let to_handler builder ~menu = { Handler.menu; builder }
  end
end
