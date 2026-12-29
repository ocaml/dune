# Create a dune-workspace file with mock repos configured.
setup_merlin_workspace() {
  setup_dev_tool_workspace
}

# Create a fake merlin package containing an executable that
# just prints a message.
make_mock_merlin_package() {
  make_mock_dev_tool_package merlin ocamlmerlin \
    "hello from fake ocamlmerlin"
}
