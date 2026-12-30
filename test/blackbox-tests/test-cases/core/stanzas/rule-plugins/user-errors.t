Rule plugins preserve argument locations and report structured user errors
directly at the offending source location.

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (using plugin 0.1)
  > EOF
  $ mkdir plugin use
  $ cat > plugin/dune <<'EOF'
  > (executable
  >  (name rules)
  >  (libraries dune-rules-plugin-lwt lwt.unix))
  > (plugin
  >  (name generate)
  >  (executable ./rules.exe))
  > EOF
  $ cat > plugin/rules.ml <<'EOF'
  > open Dune_rules_plugin_lwt
  > 
  > let decode =
  >   let open Sexp.Decoder in
  >   command
  >     [ ( "make"
  >       , fields
  >           (let+ target = field "target" filename
  >            and+ count = field "count" (located int) in
  >            fun _req ->
  >              let loc, count = count in
  >              if count <= 0 then errorf ~loc "count must be positive (got %d)" count;
  >              let target = Sexp.string (Path.Filename.to_string target) in
  >              [ Sexp.form
  >                  "rule"
  >                  [ Sexp.form "target" [ target ]
  >                  ; Sexp.form
  >                      "action"
  >                      [ Sexp.form
  >                          "write-file"
  >                          [ target; Sexp.quoted (string_of_int count ^ "\n") ]
  >                      ]
  >                  ]
  >              ]) )
  >     ; ( "join"
  >       , let+ parts = repeat1_list string in
  >         fun _req ->
  >           [ Sexp.form
  >               "rule"
  >               [ Sexp.form
  >                   "write-file"
  >                   [ Sexp.string "joined"; Sexp.string (String.concat " " parts ^ "\n") ]
  >               ]
  >           ] )
  >     ; ( "req-err"
  >       , let+ detail = string in
  >         fun req -> Request.errorf req "request error: %s" detail )
  >     ; ( "no-loc"
  >       , let+ () = return () in
  >         fun _req ->
  >           prerr_endline "plugin diagnostic before error";
  >           error ~loc:Loc.none "missing location falls back to invocation" )
  >     ; ( "crash"
  >       , let+ () = return () in
  >         fun _req -> failwith "unexpected bug" )
  >     ]
  > ;;
  > 
  > let () =
  >   Lwt_main.run (run (Lwt.wrap1 (fun req -> Request.decode decode req req)))
  > EOF

A valid invocation builds normally.

  $ cat > use/dune <<'EOF'
  > (plugin.generate make
  >  (target out)
  >  (count 3))
  > EOF
  $ dune build use/out
  $ cat _build/default/use/out
  3

An unknown subcommand highlights the bad atom and includes "did you mean" hints.

  $ cat > use/dune <<'EOF'
  > (plugin.generate mkae
  >  (target out)
  >  (count 3))
  > EOF
  $ dune build use/out
  File "use/dune", line 1, characters 17-21:
  1 | (plugin.generate mkae
                       ^^^^
  Error: Unknown value mkae
  Hint: did you mean make?
  [1]

An unknown field highlights the exact field in the dune file with hints.

  $ cat > use/dune <<'EOF'
  > (plugin.generate make
  >  (target out)
  >  (count 3)
  >  (cuont 4))
  > EOF
  $ dune build use/out
  File "use/dune", line 4, characters 2-7:
  4 |  (cuont 4))
        ^^^^^
  Error: Unknown field "cuont"
  Hint: did you mean count?
  [1]

A missing required field points to the whole invocation.

  $ cat > use/dune <<'EOF'
  > (plugin.generate make
  >  (target out))
  > EOF
  $ dune build use/out
  File "use/dune", lines 1-2, characters 0-36:
  1 | (plugin.generate make
  2 |  (target out))
  Error: Field "count" is missing
  [1]

A type error in a field argument points to the exact offending value.

  $ cat > use/dune <<'EOF'
  > (plugin.generate make
  >  (target out)
  >  (count not-an-int))
  > EOF
  $ dune build use/out
  File "use/dune", line 3, characters 8-18:
  3 |  (count not-an-int))
              ^^^^^^^^^^
  Error: Integer expected
  [1]

An explicit plugin user error raised with `error ~loc` points to the exact
offending argument without wrapping as a plugin failure.

  $ cat > use/dune <<'EOF'
  > (plugin.generate make
  >  (target out)
  >  (count 0))
  > EOF
  $ dune build use/out
  File "use/dune", line 3, characters 8-9:
  3 |  (count 0))
              ^
  Error: count must be positive (got 0)
  [1]

`Sexp.Decoder.filename` rejects invalid single-component filenames at their
source location.

  $ cat > use/dune <<'EOF'
  > (plugin.generate make
  >  (target sub/out)
  >  (count 1))
  > EOF
  $ dune build use/out
  File "use/dune", line 2, characters 9-16:
  2 |  (target sub/out)
               ^^^^^^^
  Error: Invalid filename "sub/out"
  [1]

`Sexp.Decoder.repeat1_list` and `Sexp.string` handle strings requiring quoting.

  $ cat > use/dune <<'EOF'
  > (plugin.generate join hello world)
  > EOF
  $ dune build use/joined
  $ cat _build/default/use/joined
  hello world

`Request.errorf` reports a formatted error at the invocation location.

  $ cat > use/dune <<'EOF'
  > (plugin.generate req-err "bad input")
  > EOF
  $ dune build use
  File "use/dune", line 1, characters 0-37:
  1 | (plugin.generate req-err "bad input")
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: request error: bad input
  [1]

A user error raised with `Loc.none` falls back to the invocation location and
preserves captured plugin stderr.

  $ cat > use/dune <<'EOF'
  > (plugin.generate no-loc)
  > EOF
  $ dune build use
  File "use/dune", line 1, characters 0-24:
  1 | (plugin.generate no-loc)
      ^^^^^^^^^^^^^^^^^^^^^^^^
  Error: missing location falls back to invocation
  plugin diagnostic before error
  [1]

Uncaught non-user exceptions are still reported as plugin failures.

  $ cat > use/dune <<'EOF'
  > (plugin.generate crash)
  > EOF
  $ dune build use
  File "use/dune", line 1, characters 0-23:
  1 | (plugin.generate crash)
      ^^^^^^^^^^^^^^^^^^^^^^^
  Error: Rule plugin "generate" failed:
  Failure("unexpected bug")
  [1]
