open Import
module Role = Dune_pkg.Opam_solver.For_tests.Role
module Solver_env = Dune_pkg.Solver_env
module Variable_value = Dune_pkg.Variable_value
module Package_variable_name = Dune_lang.Package_variable_name

let%expect_test "equal roles have equal hashes" =
  let bindings =
    [ Package_variable_name.arch, "x86_64"
    ; Package_variable_name.os, "linux"
    ; Package_variable_name.os_version, "24.04"
    ; Package_variable_name.os_distribution, "ubuntu"
    ; Package_variable_name.os_family, "debian"
    ; Package_variable_name.sys_ocaml_version, "5.3.0"
    ]
  in
  let platform bindings =
    List.fold_left bindings ~init:Solver_env.Variables.empty ~f:(fun env (name, value) ->
      Solver_env.Variables.set env name (Variable_value.string value))
  in
  let name = Dune_pkg.Package_name.of_string "foo" in
  let real_a = Role.real name (platform bindings) in
  let real_b = Role.real name (platform (List.rev bindings)) in
  let virtual_a, virtual_b = Role.virtual_pair () in
  printfn
    "real_equal=%b real_hash_equal=%b virtual_equal=%b virtual_hash_equal=%b"
    (Role.equal real_a real_b)
    (Role.hash real_a = Role.hash real_b)
    (Role.equal virtual_a virtual_b)
    (Role.hash virtual_a = Role.hash virtual_b);
  [%expect
    {|
    real_equal=true real_hash_equal=true virtual_equal=true virtual_hash_equal=true
    |}]
;;
