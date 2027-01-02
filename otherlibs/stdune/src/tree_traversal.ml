let traverse ~src ~dst ~on_file ~mkdir ~on_unsupported ?(on_symlink = `Resolve) () =
  let handle_kind ~src ~dst kind =
    match (kind : Unix.file_kind) with
    | S_REG -> on_file ~src ~dst
    | S_DIR ->
      mkdir ~src ~dst;
      let relative path ~dir fname = Path.relative_fname (Path.relative path dir) fname in
      Fpath.traverse
        ~dir:(Path.to_string src)
        ~init:()
        ~on_file:(fun ~dir fname () ->
          let src = relative src ~dir fname in
          let dst = relative dst ~dir fname in
          on_file ~src ~dst)
        ~on_dir:(fun ~dir fname () ->
          let src = relative src ~dir fname in
          let dst = relative dst ~dir fname in
          mkdir ~src ~dst)
        ~on_other:
          (`Call
              (fun ~dir fname kind () ->
                let src = relative src ~dir fname in
                on_unsupported ~src kind))
        ~on_symlink:
          (match on_symlink with
           | `Resolve -> `Resolve
           | `Ignore -> `Ignore
           | `Raise -> `Raise
           | `Call f ->
             `Call
               (fun ~dir fname () ->
                 let src = relative src ~dir fname in
                 (), f ~src))
        ()
    | kind -> on_unsupported ~src kind
  in
  let src_s = Path.to_string src in
  let { Unix.st_kind; _ } = Unix.lstat src_s in
  match (st_kind : Unix.file_kind) with
  | S_LNK ->
    (match on_symlink with
     | `Raise -> User_error.raise [ Pp.textf "Symlink %s is not allowed here" src_s ]
     | `Ignore -> ()
     | `Resolve ->
       let { Unix.st_kind; _ } = Unix.stat src_s in
       handle_kind ~src ~dst st_kind
     | `Call f ->
       (match f ~src with
        | None -> ()
        | Some kind -> handle_kind ~src ~dst kind))
  | kind -> handle_kind ~src ~dst kind
;;
