Warnings in a vendored project's sub-directory declared with a (subdir ...)
stanza, with no directory in the source tree. Such a directory is a virtual
directory of the source tree and inherits the vendored status of its parent.

  $ cat > dune-project <<EOF
  > (lang dune 3.0)
  > EOF

  $ cat > dune <<EOF
  > (vendored_dirs vendor)
  > EOF

  $ mkdir -p vendor/lib
  $ cat > vendor/lib/dune-project <<EOF
  > (lang dune 2.8)
  > EOF

  $ cat > vendor/lib/dune <<EOF
  > (subdir gen
  >  (rule
  >   (with-stdout-to foo.ml (echo "let f x = 1")))
  >  (rule
  >   (with-stdout-to stub.c (echo "void stub(void) {}")))
  >  (library
  >   (name foo)
  >   (foreign_stubs (language c) (names stub) (flags -O2))))
  > EOF

The generated directory is treated as vendored: OCaml warnings are disabled
and there is no warning about the foreign stubs' flags.

  $ dune build vendor/lib/gen/foo.cma

The same project, no longer vendored, gets both warnings:

  $ echo > dune
  $ dune build vendor/lib/gen/foo.cma
  File "vendor/lib/dune", line 8, characters 37-41:
  8 |   (foreign_stubs (language c) (names stub) (flags -O2))))
                                           ^^^^
  Warning: The flag set for these foreign sources overrides the `:standard` set
  of flags. However the flags in this standard set are still added to the
  compiler arguments by Dune. This might cause unexpected issues. You can
  disable this warning by defining the option `(use_standard_c_and_cxx_flags
  <bool>)` in your `dune-project` file. Setting this option to `true` will
  effectively prevent Dune from silently adding c-flags to the compiler
  arguments which is the new recommended behaviour.
  File "vendor/lib/gen/foo.ml", line 1, characters 6-7:
  1 | let f x = 1
            ^
  Error (warning 27 [unused-var-strict]): unused variable x.
  [1]

The same sub-directory, vendored again, but existing on disk and declared
data-only in the vendored project. A data-only directory is not vendored, as
on main, so both warnings are reported:

  $ cat > dune <<EOF
  > (vendored_dirs vendor)
  > EOF
  $ mkdir vendor/lib/gen
  $ cat >> vendor/lib/dune <<EOF
  > (data_only_dirs gen)
  > EOF
  $ dune build vendor/lib/gen/foo.cma
  File "vendor/lib/dune", line 8, characters 37-41:
  8 |   (foreign_stubs (language c) (names stub) (flags -O2))))
                                           ^^^^
  Warning: The flag set for these foreign sources overrides the `:standard` set
  of flags. However the flags in this standard set are still added to the
  compiler arguments by Dune. This might cause unexpected issues. You can
  disable this warning by defining the option `(use_standard_c_and_cxx_flags
  <bool>)` in your `dune-project` file. Setting this option to `true` will
  effectively prevent Dune from silently adding c-flags to the compiler
  arguments which is the new recommended behaviour.
  File "vendor/lib/gen/foo.ml", line 1, characters 6-7:
  1 | let f x = 1
            ^
  Error (warning 27 [unused-var-strict]): unused variable x.
  [1]
