open Import

let client ?handler connection init ~f =
  Client.client
    ?handler
    ~private_menu:
      [ Request (Dune_rpc.Decl.Both.Request.caller Decl.status)
      ; Request (Dune_rpc.Decl.Both.Request.caller Decl.pkg_enabled)
      ; Request
          (Dune_rpc.Decl.Both.Request.caller Decl.simulate_file_watcher_queue_overflow)
      ; Request (Dune_rpc.Decl.Both.Request.caller Decl.list_methods)
      ]
    connection
    init
    ~f
;;
