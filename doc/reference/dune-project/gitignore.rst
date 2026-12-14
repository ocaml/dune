gitignore
---------

.. describe:: (gitignore <status>)

   .. versionadded:: 3.26

   Define whether Dune automatically ignores files and directories matching
   ``.gitignore`` files in the project's source tree.

   ``<status>`` can be either ``enable`` or ``disable``. The default is
   ``disable``.

   When enabled, Dune reads ``.gitignore`` files at the project root and in
   subdirectories (ignoring ``.git/info/exclude`` and global Git ignore
   configuration for reproducibility) and refines ``:standard`` for both
   :doc:`/reference/dune/dirs` and :doc:`/reference/dune/files` stanzas. Entries
   ignored by ``.gitignore`` can still be explicitly re-included via
   ``(dirs ...)``, ``(files ...)``,
   :doc:`(data_only_dirs ...) </reference/dune/data_only_dirs>`, or
   :doc:`(vendored_dirs ...) </reference/dune/vendored_dirs>`.
