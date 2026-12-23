make_melange_project() {
  make_dune_project_with_extension "$1" melange "$2"
}

make_melange_runtime_deps_lib() {
  local dir="${1:-lib}"

  mkdir -p "$dir/nested"
  echo "Some text" > "$dir/index.txt"
  echo "Some nested text" > "$dir/nested/hello.txt"
  cat > "$dir/dune" <<-'EOF'
	(library
	 (public_name foo)
	 (modes melange)
	 (preprocess (pps melange.ppx))
	 (melange.runtime_deps index.txt nested/hello.txt))
	EOF
  cat > "$dir/foo.ml" <<-'EOF'
	external readFileSync : string -> encoding:string -> string = "readFileSync"
	[@@mel.module "fs"]
	let dirname = [%mel.raw "__dirname"]
	let () = Js.log2 "dirname:" dirname
	let file_path = "./index.txt"
	let read_asset () = readFileSync (dirname ^ "/" ^ file_path) ~encoding:"utf8"
	EOF
}

make_old_melange_field_project() {
  local field="$1"
  local value="$2"

  mkdir -p old
  cat > old/dune-project <<-'EOF'
	(lang dune 3.23)
	(using melange 0.1)
	EOF
  cat > old/dune <<- EOF
	(library
	 (name old)
	 (modes melange)
	 (${field} ${value}))
	EOF
}

make_melange_runtime_deps_project() {
  local directory_targets="${1:-}"

  cat > dune-project <<- EOF
	(lang dune 3.8)
	EOF
  if [ -n "$directory_targets" ]; then
    cat >> dune-project <<-'EOF'
	(using directory-targets 0.1)
	EOF
  fi
  cat >> dune-project <<-'EOF'
	(using melange 0.1)
	EOF
  cat > dune <<-'EOF'
	(melange.emit
	 (target output)
	 (alias mel)
	 (libraries foo)
	 (emit_stdlib false)
	 (preprocess (pps melange.ppx))
	 (runtime_deps assets/file.txt))
	EOF
}

write_melange_private_map_library() {
  cat > lib/dune <<-'EOF'
	(library
	 (name foo)
	 (public_name repro.foo)
	 (wrapped true)
	 (libraries melange)
	 (modes melange))
	EOF
  cat > lib/foo.ml <<-'EOF'
	module Foo_map = Foo_map
	EOF
  cat > lib/foo_map.mli <<-'EOF'
	module Int = Foo_mapInt
	val size : Int.t -> int
	EOF
  cat > lib/foo_map.ml <<-'EOF'
	module Int = Foo_mapInt
	let size x = Int.size x
	EOF
  cat > lib/foo_mapInt.mli <<-'EOF'
	type t
	val size : t -> int
	EOF
  cat > lib/foo_mapInt.ml <<-'EOF'
	type t = Foo_internalMapInt.t
	let size x = Foo_internalMapInt.size x
	EOF
  cat > lib/foo_internalMapInt.mli <<-'EOF'
	type t
	val size : t -> int
	EOF
  cat > lib/foo_internalMapInt.ml <<-'EOF'
	type t = int array
	let size x = Foo_internalAVLtree.size x
	EOF
  cat > lib/foo_internalAVLtree.ml <<-'EOF'
	let size x = Array.length x
	EOF
}

write_melange_repro_foo_consumer() {
  cat > app/dune <<-'EOF'
	(melange.emit
	 (target dist)
	 (alias mel)
	 (emit_stdlib false)
	 (libraries repro.foo))
	EOF
  cat > app/main.ml <<-'EOF'
	let () = ignore (Foo.Foo_map.Int.size (Obj.magic 0))
	EOF
}

make_melange_foo_library_project() {
  local dir="$1"
  local package="$2"

  mkdir -p "$dir"
  cat > "$dir/dune-project" <<- EOF
	(lang dune 3.8)
	(package (name ${package}))
	(using melange 0.1)
	EOF
  cat > "$dir/dune"
  cat > "$dir/foo.ml" <<-'EOF'
	let x = "foo"
	EOF
}

make_melange_sandbox_project() {
  local runtime_deps="${1:-}"

  cat > dune-project <<-'EOF'
	(lang dune 3.22)
	(using melange 1.0)
	EOF
  {
    cat <<-'EOF'
	(library
	 (name lib)
	 (modes melange)
	 (modules lib))
	(melange.emit
	 (target output)
	 (alias mel)
	 (modules main)
	 (libraries lib)
	 (emit_stdlib false)
	EOF
    if [ -n "$runtime_deps" ]; then
      echo " (runtime_deps ${runtime_deps})"
    fi
    echo ")"
  } > dune
  cat > lib.ml <<-'EOF'
	let message = "hello from lib"
	EOF
  cat > main.ml <<-'EOF'
	let () = Js.log Lib.message
	EOF
}

write_melange_promote_app_dune() {
  local promote="$1"

  cat > app/dune <<- EOF
	(include_subdirs unqualified)
	(melange.emit
	 (alias dist)
	 (emit_stdlib false)
	 (promote ${promote})
	 (target dist))
	EOF
}

write_melange_asset_reader() {
  local dir="${1:-.}"

  mkdir -p "$dir/assets"
  cat > "$dir/assets/file.txt" <<-'EOF'
	hello from file
	EOF
  cat > "$dir/main.ml" <<-'EOF'
	external readFileSync : string -> encoding:string -> string = "readFileSync"
	[@@mel.module "fs"]
	let dirname = [%mel.raw "__dirname"]
	let file_path = "./assets/file.txt"
	let file_content = readFileSync (dirname ^ "/" ^ file_path) ~encoding:"utf8"
	let () = Js.log file_content
	let () = Js.log (Foo.read_asset ())
	EOF
}

write_melange_dir_target_runtime_deps_lib() {
  local runtime_deps="$1"
  local file_path="$2"
  local dir="${3:-lib}"

  mkdir -p "$dir"
  cat > "$dir/dune" <<- EOF
	(rule (target (dir some_dir))
	 (action
	  (progn (system "mkdir %{target}")
	   (system "echo hello from file inside dir target > %{target}/inside-dir-target.txt"))))
	(library
	 (public_name foo)
	 (modes melange)
	 (preprocess (pps melange.ppx))
	 (melange.runtime_deps ${runtime_deps}))
	EOF
  cat > "$dir/foo.ml" <<- EOF
	external readFileSync : string -> encoding:string -> string = "readFileSync"
	[@@mel.module "fs"]
	let dirname = [%mel.raw "__dirname"]
	let () = Js.log2 "dirname:" dirname
	let file_path = "${file_path}"
	let read_asset () = readFileSync (dirname ^ "/" ^ file_path) ~encoding:"utf8"
	EOF
}

make_melange_app_with_asset_reader() {
  local dir="${1:-app}"

  write_melange_asset_reader "$dir"
  cat > "$dir/dune-project" <<-'EOF'
	(lang dune 3.8)
	(package (name app))
	(using melange 0.1)
	EOF
  cat > "$dir/dune" <<-'EOF'
	(melange.emit
	 (target output)
	 (alias mel)
	 (emit_stdlib false)
	 (libraries foo)
	 (preprocess (pps melange.ppx)))
	EOF
}

make_melange_virtual_time_project() {
  local vlib_public_name="$1"
  local impl_public_name="$2"
  local emit_impl_name="$3"

  mkdir -p vlib js_impl test
  {
    echo "(library"
    echo " (name the_lib)"
    echo " (modes melange native)"
    if [ -n "$vlib_public_name" ]; then
      echo " (public_name ${vlib_public_name})"
    fi
    echo " (virtual_modules virt))"
  } > vlib/dune
  cat > vlib/the_lib.mli <<-'EOF'
	module Time : sig
	  val gettimeofday : unit -> float
	end
	EOF
  cat > vlib/the_lib.ml <<-'EOF'
	module Time = struct
	  let gettimeofday () = Virt.gettimeofday ()
	end
	EOF
  cat > vlib/virt.mli <<-'EOF'
	val gettimeofday : unit -> float
	EOF

  {
    echo "(library"
    echo " (name timeJs)"
    if [ -n "$impl_public_name" ]; then
      echo " (public_name ${impl_public_name})"
    fi
    echo " (implements the_lib)"
    echo " (modes melange))"
  } > js_impl/dune
  cat > js_impl/virt.ml <<-'EOF'
	let gettimeofday : unit -> float = fun () -> 42.
	EOF

  cat > test/dune <<- EOF
	(melange.emit
	 (target output)
	 (libraries the_lib ${emit_impl_name})
	 (emit_stdlib false))
	EOF
}
