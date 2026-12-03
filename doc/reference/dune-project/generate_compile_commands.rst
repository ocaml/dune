generate_compile_commands
-------------------------

.. describe:: (generate_compile_commands <bool>)

   .. versionadded:: 3.26

   Enable generation of :ref:`compile_commands.json <compile-commands>` for
   the workspace. The default is ``false``. Only the setting in the workspace
   root's ``dune-project`` has an effect; nested projects cannot opt in or out.
