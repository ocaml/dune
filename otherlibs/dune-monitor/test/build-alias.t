Selecting the monitor's first preset (@check) should run the alias rule.

  $ make_dune_project 3.25
  $ cat > dune <<'EOF'
  > (rule (alias check) (action (write-file stamp checked)))
  > EOF
  $ start_dune
  $ ./pty_driver.exe build-check
  initial terminal mode is raw: true
  exit status: 0
  $ stop_dune_quiet
  $ cat _build/default/stamp
  checked
