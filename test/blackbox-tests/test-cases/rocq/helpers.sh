make_rocq_project() {
  make_dune_project_with_extension "$1" rocq "$2"
}

trace_rocq_flags () {
    local target="${1}"

    dune clean
    dune build "${target}"
    dune trace cat | jq_dune -c 'rocqFlags'
}
