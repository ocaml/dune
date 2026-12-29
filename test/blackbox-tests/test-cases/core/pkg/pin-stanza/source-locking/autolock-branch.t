Automatically locking a project that pins a Dune project to a branch.

  $ setup_source_locking_project
  $ write_pin_project "git+file://$PWD/_dependency#main"
  $ enable_pkg
  $ dune exec ./main.exe
  initial

BUG: a commit that only changes the sources is not noticed:

  $ write_dependency_version updated
  $ commit_dependency "Update"
  $ dune exec ./main.exe
  initial
