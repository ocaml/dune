open Import

(* CR-someday amokhov: Implement other commands supported by Jenga. *)

let trim =
  let info =
    let doc = "Trim the Dune cache." in
    let man =
      [ `P
          "Remove unused files from the Dune cache. A cached file is unused when no \
           build directory hardlinks to it. Files still in use are kept, since removing \
           them would not free any disk space."
      ; `P
          "By default, all unused files are removed. To keep some of them, pass one of \
           the following options. Both remove the least recently used files first and \
           only count unused files."
      ; `I
          ( "$(b,--size)=BYTES"
          , "How much to keep: remove unused files until at most BYTES of them remain." )
      ; `I
          ( "$(b,--trimmed-size)=BYTES"
          , "How much to remove: remove unused files until BYTES have been freed." )
      ; `P
          "In copy mode, build directories do not hardlink to the cache, so every cached \
           file counts as unused."
      ; `S "EXAMPLES"
      ; `Pre
          {|Removing all unused files from the Dune cache.

           \$ dune cache trim |}
      ; `Pre
          {|Keeping at most 1 GB of unused files in the Dune cache.

           \$ dune cache trim --size=1GB |}
      ; `Pre
          {|Freeing 2 GB of unused files from the Dune cache.

           \$ dune cache trim --trimmed-size=2GB |}
      ; `P
          "If the cache holds 3 GB of unused files, the last two commands both leave 1 \
           GB of them."
      ]
    in
    Cmd.info "trim" ~doc ~man
  in
  Cmd.v info
  @@ let+ debug_backtraces = Common.No_build.debug_backtraces
     and+ trimmed_size =
       Arg.(
         value
         & opt (some bytes) None
         & info
             ~docv:"BYTES"
             [ "trimmed-size" ]
             ~doc:
               (Some
                  "Amount of unused files to remove from the cache. $(docv) is the same \
                   as for $(b,--size). Cannot be combined with $(b,--size)."))
     and+ size =
       Arg.(
         value
         & opt (some bytes) None
         & info
             ~docv:"BYTES"
             [ "size" ]
             ~doc:
               (Some
                  (sprintf
                     "Amount of unused files to keep in the cache. $(docv) is the number \
                      of bytes followed by a unit. Byte units can be one of %s."
                     (String.enumerate_or
                        (List.map
                           ~f:(fun (units, _) -> List.hd units)
                           Bytes_unit.conversion_table)))))
     in
     Common.No_build.set_debug_backtraces debug_backtraces;
     Log.init No_log_file;
     let open Result.O in
     match
       let+ goal =
         match trimmed_size, size with
         | None, None -> Result.Ok Int64.max_int
         | Some trimmed_size, None -> Result.Ok trimmed_size
         | None, Some size ->
           Result.Ok (Int64.sub (Dune_cache.Trimmer.overhead_size ()) size)
         | _ -> Result.Error "please specify either --size or --trimmed-size"
       in
       Dune_cache.Trimmer.trim ~goal
     with
     | Error s -> User_error.raise [ Pp.text s ]
     | Ok { trimmed_bytes; number_of_files_removed } ->
       User_message.print
         (User_message.make
            [ Pp.textf
                "Freed %s (%d files removed)"
                (Bytes_unit.pp trimmed_bytes)
                number_of_files_removed
            ])
;;

let size =
  let info =
    let doc = "Query the size of the Dune cache." in
    let man =
      [ `P
          "Compute the total size of files in the Dune cache which are not hardlinked \
           from any build directory and output it in a human-readable form."
      ]
    in
    Cmd.info "size" ~doc ~man
  in
  Cmd.v info
  @@ let+ debug_backtraces = Common.No_build.debug_backtraces
     and+ machine_readable =
       Arg.(
         value
         & flag
         & info
             [ "machine-readable" ]
             ~doc:(Some "Outputs size as a plain number of bytes."))
     in
     Common.No_build.set_debug_backtraces debug_backtraces;
     let size = Dune_cache.Trimmer.overhead_size () in
     if machine_readable
     then User_message.print (User_message.make [ Pp.textf "%Ld" size ])
     else User_message.print (User_message.make [ Pp.textf "%s" (Bytes_unit.pp size) ])
;;

let clear =
  let info =
    let doc = "Clear the Dune cache." in
    let man = [ `P "Remove any traces of the Dune cache." ] in
    Cmd.info "clear" ~doc ~man
  in
  Cmd.v info
  @@ let+ debug_backtraces = Common.No_build.debug_backtraces in
     Common.No_build.set_debug_backtraces debug_backtraces;
     Dune_cache.Trimmer.clear ()
;;

let command =
  let info =
    let doc = "Manage Dune's shared cache of build artifacts." in
    let man =
      [ `S "DESCRIPTION"
      ; `P
          "Dune can share build artifacts between workspaces. We currently only support \
           a few subcommands; however, we plan to provide more functionality soon."
      ]
    in
    Cmd.info "cache" ~doc ~man
  in
  Cmd.group info [ trim; size; clear ]
;;
