documentation
-------------

Additional manual pages may be attached to packages using the ``documentation``
stanza. These ``.mld`` files must contain text in the same syntax as OCamldoc
comments.

.. code-block:: dune

  (documentation (<optional-fields>))

Where ``<optional-fields>`` are:

.. describe:: (package <name>)

   Specifies the package to attach the documentation to. You can omit this
   field only if the project defines exactly one package.

.. describe:: (mld_files <arg>)

   Selects manual pages using the :doc:`/reference/ordered-set-language`.
   Give file basenames without the ``.mld`` extension. The default,
   ``:standard``, selects all ``.mld`` files in the stanza's directory.

.. describe:: (files <arg>)

   Installs ``.mld`` files and assets using the same arguments as the
   :ref:`install stanza <including-files-install-stanza>`. Use ``as`` and
   ``with_prefix`` to specify their location in the documentation hierarchy.
   Dune can install these files, but it can only build documentation from
   ``.mld`` files in a flat hierarchy.

For more information, see :ref:`documentation`.
