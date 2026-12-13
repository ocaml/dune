open Stdune

let commands = Table.create (module String) 10

let register name of_args run =
  Table.add_exn commands name (fun args ->
    let t = of_args args in
    run t)
;;

(* Doesn't follow the symlinks! *)
module Stat = struct
  type data =
    | Hardlinks
    | Permissions
    | Size
    | Kind

  type t =
    { file : Path.t
    ; data : data
    }

  let data_of_string = function
    | "size" -> Size
    | "hardlinks" -> Hardlinks
    | "permissions" -> Permissions
    | "kind" -> Kind
    | s ->
      raise
        (Arg.Bad
           (sprintf "%s is invalid. hardlinks, permissions are only valid options" s))
  ;;

  let pp_stats data (stats : Unix.stats) =
    match data with
    | Size -> Int.to_string stats.st_size
    | Hardlinks -> Int.to_string stats.st_nlink
    | Permissions -> sprintf "%o" stats.st_perm
    | Kind -> sprintf "%s" (File_kind.to_string_hum stats.st_kind)
  ;;

  let name = "stat"

  let of_args = function
    | [ data; file ] ->
      let data = data_of_string data in
      let file = Path.of_filename_relative_to_initial_cwd file in
      { file; data }
    | _ -> raise (Arg.Bad (sprintf "2 arguments must be provided"))
  ;;

  let run { file; data } =
    let stats = Unix.lstat (Path.to_string file) in
    print_endline (pp_stats data stats)
  ;;

  let () = register name of_args run
end

module NativePath = struct
  let name = "native-path"

  let native_path =
    if not Sys.win32
    then fun fn -> print_endline fn
    else
      fun fn ->
        let cygpath =
          let path = Env_path.path Env.initial in
          Bin.which ~path "cygpath"
        in
        match cygpath with
        | None -> User_error.raise [ Pp.text "Unable to find cygpath in PATH" ]
        | Some cygpath ->
          let cygpath = Path.to_string cygpath in
          let args = Array.Immutable.of_list [ "-wl"; fn ] in
          ignore (Spawn.spawn ~nice:None ~prog:cygpath ~argv0:cygpath ~args ())
  ;;

  let of_args = function
    | [ fn ] -> fn
    | _ -> raise (Arg.Bad ("Usage: dune_cmd " ^ name ^ " <path>"))
  ;;

  let run fn = native_path fn
  let () = register name of_args run
end

module Wait_for_fs_clock_to_advance = struct
  let name = "wait-for-fs-clock-to-advance"

  let of_args = function
    | [] -> ()
    | _ -> raise (Arg.Bad ("Usage: dune_cmd " ^ name))
  ;;

  let run () =
    let fn = "." ^ name ^ ".tmp" in
    let fstime () =
      Unix.close (Unix.openfile fn [ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o644);
      let t = (Unix.stat fn).st_ctime in
      Unix.unlink fn;
      t
    in
    let t = fstime () in
    while fstime () <= t do
      Unix.sleepf 0.01
    done
  ;;

  let () = register name of_args run
end

module Cat = struct
  let name = "cat"

  let of_args = function
    | [ file ] -> file
    | _ -> raise (Arg.Bad "Usage: dune_cmd cat <file>")
  ;;

  let run p = print_string (Io.String_path.read_file_exn p)
  let () = register name of_args run
end

module Tee = struct
  let name = "tee"

  let of_args = function
    | files -> List.map files ~f:(fun f -> Path.of_filename_relative_to_initial_cwd f)
  ;;

  let run files =
    let lines = Io.input_lines stdin in
    List.iter files ~f:(fun file -> Io.write_lines file lines);
    List.iter lines ~f:(fun line -> print_endline line)
  ;;

  let () = register name of_args run
end

module Exists = struct
  type t = Path of Path.t

  let name = "exists"

  let of_args = function
    | [ path ] -> Path (Path.of_filename_relative_to_initial_cwd path)
    | _ -> raise (Arg.Bad "Usage: dune_cmd exists <path>")
  ;;

  let run (Path path) =
    Path.to_string path |> Fpath.exists |> Bool.to_string |> print_string
  ;;

  let () = register name of_args run
end

module Expand_lines = struct
  let name = "expand_lines"

  let of_args = function
    | [] -> ()
    | _ -> raise (Arg.Bad ("Usage: dune_cmd " ^ name))
  ;;

  let run () =
    let re = Re.compile (Re.str "\\n") in
    set_binary_mode_in stdin true;
    set_binary_mode_out stdout true;
    let rec loop () =
      match input_line stdin with
      | exception End_of_file -> ()
      | s ->
        print_endline (Re.replace_string ~all:true re s ~by:"\n");
        loop ()
    in
    loop ()
  ;;

  let () = register name of_args run
end

module Sanitizer = struct
  module Configurator = Configurator.V1

  let make_ext_replace config =
    let tbl =
      List.filter_map
        [ "ext_exe"; "ext_dll"; "ext_asm"; "ext_lib"; "ext_obj" ]
        ~f:(fun var ->
          match Configurator.ocaml_config_var config var with
          | Some "" -> None
          | Some s -> Some (s, "$" ^ var)
          | None ->
            (match var, Configurator.ocaml_config_var config "system" with
             | "ext_exe", Some "Win32" -> Some (".exe", var)
             | _ -> None))
    in
    let re =
      Re.(
        compile
          (seq [ diff any (char '/'); alt (List.map tbl ~f:(fun (s, _) -> str s)); eow ]))
    in
    let map = String.Map.of_list_reduce tbl ~f:(fun _ x -> x) in
    fun s ->
      Re.replace re s ~f:(fun g ->
        let s = Re.Group.get g 0 in
        sprintf "%c%s" s.[0] (String.Map.find_exn map (String.drop s 1)))
  ;;

  let name = "sanitize"

  let of_args = function
    | [] -> ()
    | _ -> raise (Arg.Bad "Usage: dune_cmd sanitize takes no arguments")
  ;;

  let run () =
    let config = Configurator.create "sanitizer" in
    let sanitize = make_ext_replace config in
    let rec loop () =
      match input_line stdin with
      | exception End_of_file -> ()
      | line ->
        print_endline (sanitize line);
        loop ()
    in
    loop ()
  ;;

  let () = register name of_args run
end

module Count_lines = struct
  type t =
    | Stdin
    | File of Path.t

  let name = "count-lines"

  let count_lines ic =
    let rec loop n =
      match input_line ic with
      | exception End_of_file -> n
      | _line -> loop (n + 1)
    in
    loop 0
  ;;

  let of_args = function
    | [] -> Stdin
    | [ file ] -> File (Path.of_filename_relative_to_initial_cwd file)
    | _ -> raise (Arg.Bad "Usage: dune_cmd count-lines <file>")
  ;;

  let run t =
    let n =
      match t with
      | Stdin -> count_lines stdin
      | File p -> Io.with_file_in_exn p ~binary:false ~f:count_lines
    in
    Printf.printf "%d\n%!" n
  ;;

  let () = register name of_args run
end

module Exit_code = struct
  let name = "exit-code"

  let of_args = function
    | [ code ] ->
      (match int_of_string_opt code with
       | Some code -> code
       | None -> raise (Arg.Bad "exit code must be an integer"))
    | _ -> raise (Arg.Bad "Usage: dune_cmd exit-code <code>")
  ;;

  let run code = exit code
  let () = register name of_args run
end

module Count_args = struct
  let name = "count-args"
  let of_args args = args
  let run args = Printf.printf "Number of args: %d\n%!" (List.length args)
  let () = register name of_args run
end

module Printenv = struct
  let name = "printenv"

  let of_args = function
    | [] -> raise (Arg.Bad "Usage: dune_cmd printenv <var>...")
    | vars -> vars
  ;;

  let print_var var =
    match Sys.getenv var with
    | value -> Printf.printf "%s=%s\n%!" var value
    | exception Not_found -> Printf.printf "%s is not set\n%!" var
  ;;

  let run vars = List.iter vars ~f:print_var
  let () = register name of_args run
end

module Echo_outputs = struct
  let name = "echo-outputs"

  let of_args = function
    | [ arg ] -> arg
    | _ -> raise (Arg.Bad "Usage: dune_cmd echo-outputs <arg>")
  ;;

  let run arg =
    Printf.printf "o %s\n%!" arg;
    Printf.eprintf "e %s\n%!" arg
  ;;

  let () = register name of_args run
end

module Append_to_lines = struct
  let name = "append-to-lines"

  let of_args = function
    | [ arg ] -> arg
    | _ -> raise (Arg.Bad "Usage: dune_cmd append-to-lines <arg>")
  ;;

  let run arg =
    let rec loop () =
      match read_line () with
      | exception End_of_file -> ()
      | line ->
        Printf.printf "%s | o %s\n%!" line arg;
        Printf.eprintf "%s | e %s\n%!" line arg;
        loop ()
    in
    loop ()
  ;;

  let () = register name of_args run
end

module Make_dir_with_files = struct
  let name = "make-dir-with-files"

  let of_args = function
    | [ dir ] -> dir
    | _ -> raise (Arg.Bad "Usage: dune_cmd make-dir-with-files <dir>")
  ;;

  let write dir file =
    let path = Filename.concat dir file in
    Io.String_path.write_file_exn path (file ^ " contents\n")
  ;;

  let run dir =
    Unix.mkdir dir 0o777;
    write dir "foo";
    write dir "bar"
  ;;

  let () = register name of_args run
end

module Cat_dir = struct
  let name = "cat-dir"

  let of_args = function
    | [ dir ] -> dir
    | _ -> raise (Arg.Bad "Usage: dune_cmd cat-dir <dir>")
  ;;

  let run dir =
    Sys.readdir dir
    |> Array.to_list
    |> List.sort ~compare:String.compare
    |> List.iter ~f:(fun file ->
      let contents = Io.String_path.read_file_exn (Filename.concat dir file) in
      Printf.printf "%s:\n%s\n" file contents)
  ;;

  let () = register name of_args run
end

module Make_fakenode_modules = struct
  let name = "make-fakenode-modules"

  let of_args = function
    | [] -> ()
    | _ -> raise (Arg.Bad "Usage: dune_cmd make-fakenode-modules")
  ;;

  let run () =
    Unix.mkdir "fakenode_modules" 0o777;
    Unix.mkdir "fakenode_modules/foo" 0o777;
    Io.String_path.write_file_exn "fakenode_modules/foo/file" "";
    Unix.symlink "file" "./fakenode_modules/foo/bar"
  ;;

  let () = register name of_args run
end

module Spawn_stray_process = struct
  let name = "spawn-stray-process"

  let of_args = function
    | [] -> `Parent
    | [ "sub" ] -> `Child
    | _ -> raise (Arg.Bad "Usage: dune_cmd spawn-stray-process")
  ;;

  let run = function
    | `Parent ->
      let command = Stdlib.Filename.quote_command Sys.executable_name [ name; "sub" ] in
      exit (Sys.command command)
    | `Child ->
      let oc = open_out (Sys.getenv "BEACON_FILE") in
      Fun.protect
        ~finally:(fun () -> close_out_noerr oc)
        (fun () -> Printf.fprintf oc "%d" (Unix.getpid ()));
      Unix.sleep max_int
  ;;

  let () = register name of_args run
end

module Sigterm_cleanup_sleeper = struct
  let name = "sigterm-cleanup-sleeper"

  let of_args = function
    | [] -> ()
    | _ -> raise (Arg.Bad "Usage: dune_cmd sigterm-cleanup-sleeper")
  ;;

  let touch dir file contents =
    let path = Filename.concat dir file in
    Io.String_path.write_file_exn path contents
  ;;

  let run () =
    let dir = Sys.getenv "TEST_DIR" in
    Sys.set_signal Sys.sigint Sys.Signal_ignore;
    Sys.set_signal
      Sys.sigterm
      (Sys.Signal_handle (fun _ -> touch dir "cleanup_ran" "cleanup ran\n"));
    touch dir "ready" "";
    while true do
      Unix.sleepf 0.1
    done
  ;;

  let () = register name of_args run
end

module Override_on = struct
  module Configurator = Configurator.V1

  type t =
    { system_to_override_on : string
    ; desired_output : string
    }

  let name = "override-on"

  let copy_stdin () =
    let rec loop () =
      match input_line stdin with
      | exception End_of_file -> ()
      | line ->
        print_endline line;
        loop ()
    in
    loop ()
  ;;

  let of_args = function
    | [ system_to_override_on; desired_output ] ->
      { system_to_override_on; desired_output }
    | _ ->
      raise
        (Arg.Bad "Usage: dune_cmd override-on <system-to-override-on> <desired-output>")
  ;;

  let run { system_to_override_on; desired_output } =
    let config = Configurator.create "override-on" in
    match Configurator.ocaml_config_var config "system" with
    | Some system when String.equal system system_to_override_on ->
      print_endline desired_output
    | _ -> copy_stdin ()
  ;;

  let () = register name of_args run
end

module Rewrite_path = struct
  let name = "rewrite-path"

  let of_args = function
    | [ path ] -> path
    | _ -> raise (Arg.Bad "Usage: dune_cmd rewrite-path <path>")
  ;;

  let run path =
    match Build_path_prefix_map.decode_map (Sys.getenv "BUILD_PATH_PREFIX_MAP") with
    | Error msg -> failwith msg
    | Ok map -> print_string (Build_path_prefix_map.rewrite map path)
  ;;

  let () = register name of_args run
end

module Find_by_contents = struct
  let name = "find-file-by-contents-regexp"

  let of_args = function
    | [ path; contents_regexp ] -> path, Str.regexp contents_regexp
    | _ -> raise (Arg.Bad "Usage: dune_cmd find-files-by-contents-regexp <path> <regexp>")
  ;;

  let rec find_files ~dir regexp : _ list =
    List.concat_map
      (List.sort (Sys.readdir dir |> Array.to_list) ~compare:String.compare)
      ~f:(fun name ->
        let path = Filename.concat dir name in
        let stats = Unix.stat path in
        match stats.st_kind with
        | S_DIR -> find_files ~dir:path regexp
        | S_REG ->
          let s = Io.String_path.read_file_exn path in
          if Str.string_match regexp s 0 then [ Printf.sprintf "%s\n" path ] else []
        | _other -> [])
  ;;

  let run (dir, regexp) =
    match find_files ~dir regexp with
    | [] ->
      Format.eprintf "No files found matching pattern@.%!";
      exit 1
    | [ res ] -> Printf.printf "%s\n" res
    | _ :: _ as files ->
      Format.eprintf "Multiple files found matching pattern@.%!";
      List.iter files ~f:(fun file -> Printf.printf "%s\n%!" file);
      exit 1
  ;;

  let () = register name of_args run
end

module Wait_for_file_to_appear = struct
  type t = { file : Path.t }

  let name = "wait-for-file-to-appear"

  let of_args = function
    | [ file ] ->
      let file = Path.of_filename_relative_to_initial_cwd file in
      { file }
    | _ -> raise (Arg.Bad "1 argument must be provided")
  ;;

  let run { file } =
    while not (Fpath.exists (Path.to_string file)) do
      Unix.sleepf 0.01
    done
  ;;

  let () = register name of_args run
end

module Mksocket = struct
  let name = "mksocket"

  let of_args = function
    | [ path ] -> path
    | _ -> raise (Arg.Bad "Usage: dune_cmd mksocket <path>")
  ;;

  let run path =
    let sock = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    Unix.bind sock (Unix.ADDR_UNIX path);
    Unix.close sock
  ;;

  let () = register name of_args run
end

module Hold_rpc_client = struct
  type t =
    { socket_path : string
    ; connected_file : string
    }

  let name = "hold-rpc-client"
  let usage = "Usage: dune_cmd hold-rpc-client <socket> <connected-file>"

  let of_args = function
    | [ socket_path; connected_file ] -> { socket_path; connected_file }
    | _ -> raise (Arg.Bad usage)
  ;;

  let run { socket_path; connected_file } =
    let socket = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    match Unix.connect socket (Unix.ADDR_UNIX socket_path) with
    | exception exn ->
      Unix.close socket;
      raise exn
    | () ->
      let (_ : int) = Unix.write_substring socket "(" 0 1 in
      Io.String_path.write_file_exn connected_file "";
      while true do
        Unix.sleep 3600
      done
  ;;

  let () = register name of_args run
end

module Fake_rpc_server = struct
  type mode =
    | Drop
    | Code_error

  type t =
    { mode : mode
    ; socket_path : string
    ; ready_file : string
    }

  let name = "fake-rpc-server"
  let usage = "Usage: dune_cmd fake-rpc-server (drop | code-error) <socket> <ready-file>"

  let of_args = function
    | [ "drop"; socket_path; ready_file ] -> { mode = Drop; socket_path; ready_file }
    | [ "code-error"; socket_path; ready_file ] ->
      { mode = Code_error; socket_path; ready_file }
    | _ -> raise (Arg.Bad usage)
  ;;

  let write_sexp oc sexp =
    Csexp.to_channel oc sexp;
    flush oc
  ;;

  let read_sexp ic =
    match Csexp.input ic with
    | Ok _ -> ()
    | Error _ -> ()
  ;;

  let run { mode; socket_path; ready_file } =
    let server = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    Exn.protect
      ~finally:(fun () ->
        Unix.close server;
        Fpath.unlink_no_err socket_path)
      ~f:(fun () ->
        Unix.bind server (Unix.ADDR_UNIX socket_path);
        Unix.listen server 5;
        Io.String_path.write_file_exn ready_file "";
        let client, _ = Unix.accept server in
        Exn.protect
          ~finally:(fun () -> Unix.close client)
          ~f:(fun () ->
            match mode with
            | Drop ->
              let buf = Bytes.create 16 in
              let (_ : int) = Unix.read client buf 0 16 in
              ()
            | Code_error ->
              let ic = Unix.in_channel_of_descr client in
              let oc = Unix.out_channel_of_descr client in
              let atom s = Csexp.Atom s in
              let list l = Csexp.List l in
              let response id result =
                list [ list [ atom "id"; id ]; list [ atom "result"; result ] ]
              in
              read_sexp ic;
              write_sexp
                oc
                (response (list [ atom "initialize" ]) (list [ atom "ok"; list [] ]));
              read_sexp ic;
              write_sexp
                oc
                (response
                   (list [ atom "version menu" ])
                   (list [ atom "ok"; list [ list [ atom "ping"; atom "1" ] ] ]));
              read_sexp ic;
              let payload =
                list
                  [ list
                      [ list [ atom "exn"; atom "Failure(\"boom\")" ]
                      ; list
                          [ atom "backtrace"
                          ; atom
                              "Raised at Foo.bar in file \"foo.ml\", line 1\n\
                               Called from Baz.qux"
                          ]
                      ]
                  ]
              in
              write_sexp
                oc
                (response
                   (list [ atom "auto"; atom "0" ])
                   (list
                      [ atom "error"
                      ; list
                          [ list [ atom "kind"; atom "Code_error" ]
                          ; list [ atom "message"; atom "server error" ]
                          ; list [ atom "payload"; payload ]
                          ]
                      ]))))
  ;;

  let () = register name of_args run
end

(* implements `exec -a` in a portable way *)
module Exec_a = struct
  type t =
    { argv0 : string
    ; prog : string
    ; args : string list
    }

  let name = "exec-a"

  let of_args = function
    | argv0 :: prog :: args -> { argv0; prog; args }
    | _ -> raise (Arg.Bad "Required arguments are <argv0> <program> [argument]...")
  ;;

  let run { argv0; prog; args } =
    let args = Array.of_list @@ (argv0 :: args) in
    Unix.execvp prog args
  ;;

  let () = register name of_args run
end

module Sed = struct
  type io =
    | Inplace of Path.t
    | Stdio

  type action =
    | Subst of
        { rex : Re.re
        ; replacement : string
        }
    | Subst_unique of
        { rex : Re.re
        ; replacement : string
        }
    | Delete of Re.re
    | Delete_between of
        { from : Re.re
        ; to' : Re.re
        }
    | Print_from of Re.re
    | Print_until of Re.re

  type t =
    { io : io
    ; action : action
    }

  let io = function
    | Some p -> Inplace p
    | None -> Stdio
  ;;

  let subst ?file ~rex ~replacement () =
    let io = io file in
    let action = Subst { rex; replacement } in
    { io; action }
  ;;

  let subst_unique ?file ~rex ~replacement () =
    let io = io file in
    let action = Subst_unique { rex; replacement } in
    { io; action }
  ;;

  let delete ?file ~rex () =
    let io = io file in
    let action = Delete rex in
    { io; action }
  ;;

  let delete_between ?file ~from ~to' () =
    let io = io file in
    let action = Delete_between { from; to' } in
    { io; action }
  ;;

  let print_from ?file ~rex () =
    let io = io file in
    let action = Print_from rex in
    { io; action }
  ;;

  let print_until ?file ~rex () =
    let io = io file in
    let action = Print_until rex in
    { io; action }
  ;;

  let filter_fold ~init inputs ~f =
    inputs |> List.fold_left ~init:(init, []) ~f |> snd |> List.rev
  ;;

  let run_action inputs = function
    | Subst { rex; replacement } ->
      List.map inputs ~f:(fun line ->
        Re.Pcre.substitute ~rex ~subst:(fun _ -> replacement) line)
    | Subst_unique { rex; replacement } ->
      let tbl = Table.create (module String) 16 in
      let count =
        List.fold_left inputs ~init:0 ~f:(fun counter line ->
          List.fold_left
            (Re.Pcre.full_split ~rex line)
            ~init:counter
            ~f:(fun counter token ->
              match token with
              | Re.Pcre.Delim matched ->
                (match Table.find tbl matched with
                 | Some _ -> counter
                 | None ->
                   let n = counter + 1 in
                   Table.set tbl matched n;
                   n)
              | _ -> counter))
      in
      List.map inputs ~f:(fun line ->
        Re.Pcre.full_split ~rex line
        |> List.map ~f:(fun token ->
          match token with
          | Re.Pcre.Text s -> s
          | Re.Pcre.Delim matched ->
            let n = Table.find_exn tbl matched in
            if count <= 1 then replacement else Printf.sprintf "%s%d" replacement n
          | Re.Pcre.Group (_, s) -> s
          | Re.Pcre.NoGroup -> "")
        |> String.concat ~sep:"")
    | Delete rex -> List.filter inputs ~f:(fun line -> not @@ Re.Pcre.pmatch ~rex line)
    | Delete_between { from; to' } ->
      inputs
      |> filter_fold ~init:true ~f:(fun (print, lines) line ->
        match print with
        | true ->
          (match Re.Pcre.pmatch ~rex:from line with
           | true -> false, lines
           | false -> true, line :: lines)
        | false ->
          (match Re.Pcre.pmatch ~rex:to' line with
           | true -> true, lines
           | false -> false, lines))
    | Print_from rex ->
      inputs
      |> filter_fold ~init:false ~f:(fun (print, lines) line ->
        match print with
        | true -> print, line :: lines
        | false ->
          let print = Re.Pcre.pmatch ~rex line in
          (match print with
           | true -> print, line :: lines
           | false -> print, lines))
    | Print_until rex ->
      inputs
      |> filter_fold ~init:true ~f:(fun (print, lines) line ->
        match print with
        | false -> print, lines
        | true ->
          (match Re.Pcre.pmatch ~rex line with
           | true -> false, line :: lines
           | false -> print, line :: lines))
  ;;

  (* unlike Io.write_lines, do not append \n at the last line *)
  let rec write_lines ~outputs oc =
    match outputs with
    | [] -> ()
    | [ last ] -> output_string oc last
    | line :: outputs ->
      output_string oc line;
      output_char oc '\n';
      write_lines ~outputs oc
  ;;

  let run { io; action } =
    let inputs, output =
      match io with
      | Inplace p ->
        let inputs = p |> Io.read_file_exn |> String.split_on_char ~sep:'\n' in
        let output outputs =
          let temp = p |> Path.to_string |> sprintf "%s.tmp" |> Path.of_string in
          Io.with_file_out temp ~f:(write_lines ~outputs);
          Unix.rename (Path.to_string temp) (Path.to_string p)
        in
        inputs, output
      | Stdio ->
        let inputs = Io.input_lines stdin in
        let output outputs =
          write_lines stdout ~outputs;
          (* on stdout, write a trailing \n *)
          output_char stdout '\n'
        in
        inputs, output
    in
    let outputs = run_action inputs action in
    output outputs
  ;;
end

module Run_sed (C : sig
    val name : string
    val of_args : string list -> Sed.t
  end) =
struct
  let () = register C.name C.of_args Sed.run
end

module Subst = Run_sed (struct
    let name = "subst"

    let of_args = function
      | pattern :: replacement :: optional ->
        let rex = Re.Pcre.regexp pattern in
        let file =
          match optional with
          | [] -> None
          | [ filename ] -> Some (Path.of_filename_relative_to_initial_cwd filename)
          | _ :: _ :: _ -> raise (Arg.Bad "Too many arguments")
        in
        Sed.subst ?file ~rex ~replacement ()
      | _ -> raise (Arg.Bad "Required arguments are <pattern> <replacement> [file]")
    ;;
  end)

module Subst_unique = Run_sed (struct
    let name = "subst-unique"

    let of_args = function
      | pattern :: replacement :: optional ->
        let rex = Re.Pcre.regexp pattern in
        let file =
          match optional with
          | [] -> None
          | [ filename ] -> Some (Path.of_filename_relative_to_initial_cwd filename)
          | _ :: _ :: _ -> raise (Arg.Bad "Too many arguments")
        in
        Sed.subst_unique ?file ~rex ~replacement ()
      | _ -> raise (Arg.Bad "Required arguments are <pattern> <replacement> [file]")
    ;;
  end)

module Delete = Run_sed (struct
    let name = "delete"

    let of_args = function
      | pattern :: optional ->
        let rex = Re.Pcre.regexp pattern in
        let file =
          match optional with
          | [] -> None
          | [ filename ] -> Some (Path.of_filename_relative_to_initial_cwd filename)
          | _ :: _ :: _ -> raise (Arg.Bad "Too many arguments")
        in
        Sed.delete ?file ~rex ()
      | _ -> raise (Arg.Bad "Required arguments are <pattern> [file]")
    ;;
  end)

module Delete_between = Run_sed (struct
    let name = "delete-between"

    let of_args = function
      | from :: to' :: optional ->
        let from = Re.Pcre.regexp from in
        let to' = Re.Pcre.regexp to' in
        let file =
          match optional with
          | [] -> None
          | [ filename ] -> Some (Path.of_filename_relative_to_initial_cwd filename)
          | _ :: _ :: _ -> raise (Arg.Bad "Too many arguments")
        in
        Sed.delete_between ?file ~from ~to' ()
      | _ -> raise (Arg.Bad "Required arguments are <start-pattern> <end-pattern> [file]")
    ;;
  end)

module Print_after = Run_sed (struct
    let name = "print-from"

    let of_args = function
      | pattern :: optional ->
        let rex = Re.Pcre.regexp pattern in
        let file =
          match optional with
          | [] -> None
          | [ filename ] -> Some (Path.of_filename_relative_to_initial_cwd filename)
          | _ :: _ :: _ -> raise (Arg.Bad "Too many arguments")
        in
        Sed.print_from ?file ~rex ()
      | _ -> raise (Arg.Bad "Required arguments are <pattern> [file]")
    ;;
  end)

module Print_until = Run_sed (struct
    let name = "print-until"

    let of_args = function
      | pattern :: optional ->
        let rex = Re.Pcre.regexp pattern in
        let file =
          match optional with
          | [] -> None
          | [ filename ] -> Some (Path.of_filename_relative_to_initial_cwd filename)
          | _ :: _ :: _ -> raise (Arg.Bad "Too many arguments")
        in
        Sed.print_until ?file ~rex ()
      | _ -> raise (Arg.Bad "Required arguments are <pattern> [file]")
    ;;
  end)

let () =
  let name, args =
    match Array.to_list Sys.argv with
    | _ :: name :: args -> name, args
    | [] -> assert false
    | [ _ ] ->
      Format.eprintf "No arguments passed@.%!";
      exit 1
  in
  match Table.find commands name with
  | None ->
    Format.eprintf "No command named %S found" name;
    exit 1
  | Some run -> run args
;;
