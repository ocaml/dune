%{bin:...} for a binary added via (env (binaries ...)).

  $ make_dune_project 3.24
  $ cat >dune <<'EOF'
  > (executable (name mybin))
  > (env (_ (binaries (mybin.exe as myothername))))
  > (rule
  >  (deps %{bin:myothername})
  >  (action
  >   (progn
  >    (with-stdout-to bin-path
  >     (echo %{bin:myothername}))
  >    (with-stdout-to path-output
  >     (bash "echo $PATH")))))
  > EOF
  $ cat >mybin.ml <<'EOF'
  > let () = print_endline "hello"
  > EOF

  $ dune build bin-path

The pform resolves to the .bin/ symlink:

  $ cat _build/default/bin-path
  .bin/myothername

The rule depends on the .bin/ symlink:

  $ dune rules --format=json _build/default/bin-path \
  >   | jq_dune '.[] | ruleDepFilePaths'
  "_build/default/.bin/myothername"

The action's PATH gets the .bin/ symlink directory:

  $ env_added "$(cat _build/default/path-output)" "$PATH" | censor
  $PWD/_build/.sandbox/$DIGEST/default/.bin

An include_subdirs child inherits the binary even though its ordinary rules
come from the group root. Its generated .bin directory remains accessible.

  $ echo '(include_subdirs unqualified)' >> dune
  $ mkdir child
  $ dune build _build/default/child/.bin/myothername
  $ _build/default/child/.bin/myothername
  hello
