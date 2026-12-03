@check
======

This alias corresponds to the set of targets necessary for development tools to
work correctly. For example, it will build ``*.cmi``, ``*.cmt``, and ``*.cmti``
files so that Merlin and ``ocaml-lsp-server`` can be used in the project.
It is also useful in the development loop because it will catch compilation
errors without executing expensive operations such as linking executables.

If you set ``(generate_compile_commands true)`` in the workspace root's
``dune-project``, this alias also generates ``compile_commands.json`` for C
and C++ foreign stubs and promotes it to the workspace root. See
:ref:`compile-commands` for details.

.. seealso:: :doc:`ocaml-index` for a fast feedback loop that
   also indexes the project.
