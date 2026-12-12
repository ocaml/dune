foreign_library
---------------

The ``foreign_library`` stanza describes archives of separately compiled foreign
object files that can be packaged with an OCaml library or linked into an OCaml
executable. See :doc:`/reference/foreign-archives` for further details and
examples.

.. describe:: (c_library_flags <flags>)

   .. versionadded:: 3.23

   Specifies linker flags to pass to ``ocamlmklib`` when building the foreign
   archive. For example, use ``(c_library_flags -lfoo)`` to link the shared
   library against ``libfoo``.

   ``<flags>`` uses the :doc:`/reference/ordered-set-language`.
