A recipe can pass %{make} to a script. It should get a name, like in opam. On
Windows, a path has backslashes, which are lost when a makefile runs $(MAKE) from
a shell.

  $ make_lockdir
  $ make_lockpkg script <<'EOF'
  > (version 0.0.1)
  > (build (run sh script.sh %{make}))
  > EOF
  $ mkdir -p ${source_lock_dir}/script.files
  $ cat > ${source_lock_dir}/script.files/script.sh <<'EOF'
  > case "$1" in
  >   */* | *\\*) echo path ;;
  >   *) echo name ;;
  > esac
  > EOF

CR: The script gets a path.

  $ build_pkg script
  path
