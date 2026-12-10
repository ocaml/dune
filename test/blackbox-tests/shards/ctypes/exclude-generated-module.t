Show error in ctypes when the `(modules ..)` stanza excludes the generated
module

  $ cat > dune-project <<EOF
  > (lang dune 3.22)
  > (using ctypes 0.3)
  > (package (name a))
  > EOF

  $ cat > type_description.ml <<'EOF'
  > module Types (_ : Ctypes.TYPE) = struct
  > end
  > EOF

  $ cat > dune << EOF
  > (library
  >  (public_name a)
  >  (modules Type_description)
  >  (libraries ctypes.stubs)
  >  (ctypes
  >    (external_library_name libzstd)
  >    (type_description
  >     (instance Types)
  >     (functor Type_description))
  >    (generated_types Types_generated)
  >    (generated_entry_point C)))
  > EOF

  $ dune build
  File "dune", line 3, characters 10-26:
  3 |  (modules Type_description)
                ^^^^^^^^^^^^^^^^
  Error: The (ctypes) field needs the following modules, but they are excluded
  by the (modules) field:
  - Libzstd__type_gen
  - Libzstd__c_generated_types
  - Types_generated
  - C
  Hint: Add these modules to the (modules) field.
  [1]
