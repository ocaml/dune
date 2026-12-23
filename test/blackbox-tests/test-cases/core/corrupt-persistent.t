  $ make_dune_project 2.0

  $ cat > dune << EOF
  > (rule (target a) (deps) (action (bash "echo a > a")))
  > EOF

  $ dune build a

Delete last 10 chars of the .db file to corrupt it

  $ truncate -s -10 _build/.db

Dune log the corrupted file and recover

  $ dune build a
  $ dune trace cat | jq_dune 'logs("corrupt")'
  {
    "message": "Warning: Failed to load corrupted file",
    "file": "_build/.db",
    "error": "input_value: truncated object"
  }

Truncate right after the magic header (0 bytes of Marshal payload)

  $ magic_len=$(awk -F: '{print length($1) + 1; exit}' _build/.db)
  $ truncate -s "$magic_len" _build/.db
  $ dune build a
  $ dune trace cat | jq_dune 'logs("corrupt")'
  {
    "message": "Warning: Failed to load corrupted file",
    "file": "_build/.db",
    "error": "End_of_file"
  }
