deprecated_library_name
-----------------------

.. versionadded:: 2.0

The ``deprecated_library_name`` stanza redirects dependencies on a renamed
library from its old public name to its new one. Both fields are required:

.. code:: dune

    (deprecated_library_name
     (old_public_name <name>)
     (new_public_name <name>))

.. describe:: (old_public_name <name>)

   Specifies the deprecated public name. It can also be one of the names in
   the ``deprecated_package_names`` field of the package declaration in
   ``dune-project``. This lets you migrate from build systems that, unlike
   Dune, allow library names without the package name as a prefix.

.. describe:: (new_public_name <name>)

   Specifies the replacement public name, which must differ from the old name.
   The new name need not exist when the stanza is defined. Dune resolves it
   only when a dependency uses the old name.
