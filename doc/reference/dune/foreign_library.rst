foreign_library
---------------

.. versionadded:: 2.0

The ``foreign_library`` stanza builds an archive of foreign object files.
You can package it with an OCaml library or link it into an OCaml executable.
See :doc:`/reference/foreign-archives` for details and examples.

The ``language``, ``names``, ``flags``, ``include_dirs``, and ``extra_deps``
fields work as in :doc:`/reference/foreign-stubs`. You cannot use ``mode``
in a ``foreign_library`` stanza.

.. describe:: (archive_name <name>)

   Sets the name used to refer to the archive in ``foreign_archives``.
   This field is required. Omit the directory, file prefix, and extension.

.. describe:: (enabled_if <blang expression>)

   .. versionadded:: 3.14

   Enables the stanza only when the :doc:`/reference/boolean-language`
   expression is true. You can define the same archive in multiple stanzas
   if at most one is enabled.

.. describe:: (extra_objects <object-names>)

   .. versionadded:: 3.19

   Adds separately compiled object files to the archive. Omit the object file
   extension. This field uses the :doc:`/reference/ordered-set-language` and
   supports ``(:include ...)``.

.. describe:: (c_library_flags <flags>)

   .. versionadded:: 3.23

   Specifies linker flags to pass to ``ocamlmklib`` when building the foreign
   archive. For example, use ``(c_library_flags -lfoo)`` to link the shared
   library against ``libfoo``.

   ``<flags>`` uses the :doc:`/reference/ordered-set-language`.
