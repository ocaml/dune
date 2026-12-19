copy_files
----------

The ``copy_files`` and ``copy_files#`` stanzas add rules that copy files from
another directory into the current directory on demand.

The short form:

.. code:: dune

   (copy_files <glob>)

is equivalent to the long form (available since Dune 2.7):

.. code:: dune

   (copy_files
    <optional-fields>
    (files <glob>))

For example:

.. code:: dune

   (copy_files ../config/*.json)

.. describe:: (files <glob>)

   Specifies which files to copy. This field is required in the long form.
   ``<glob>`` is a path with a glob basename, such as ``../dir/*.ml`` or
   ``sub/*.ml``:

   - The directory component specifies the directory to copy from and must
     differ from the current directory. It may use :doc:`/concepts/variables`
     (such as ``%{project_root}``) or, since Dune 2.7, an absolute path.
   - The basename component is matched using Dune's :ref:`glob <glob>` syntax.

   .. note::

      The ``files`` field takes a glob directly. It is not a dependency
      specification, so forms such as ``(glob_files <glob>)`` and
      ``(glob_files_rec <glob>)`` are not accepted. Recursive copying is not
      supported by ``copy_files``; use explicit ``copy_files`` stanzas or rules
      for each directory that should be copied.

   Starting from Dune 3.17, it is an error for ``<glob>`` to match no files.

``<optional-fields>`` are:

.. describe:: (alias <alias-name>)

   Specifies an alias to attach the copied targets to. Available since Dune 2.7.

.. describe:: (mode <mode>)

   Specifies how to handle the targets. See :ref:`modes` for details. Available
   since Dune 2.7. Since Dune 3.26, ``--ignore-promoted-rules`` ignores
   ``copy_files`` stanzas with ``(mode promote)``, like promoted rules.

.. describe:: (enabled_if <blang expression>)

   Conditionally disables this stanza. The condition is specified using the
   :doc:`/reference/boolean-language`. Available since Dune 2.8.

.. describe:: (only_sources [<blang expression>])

   Specifies that ``<glob>`` is matched against the source tree rather than the
   build tree. This is useful when generated targets in the source directory's
   build tree should be ignored. The ``<blang expression>`` defaults to ``true``
   when omitted (i.e. ``(only_sources)``), and the field itself defaults to
   ``false`` when absent. Available since Dune 3.14.

   For example:

   .. code:: dune

      (copy_files
       (only_sources)
       (files ../templates/*.html))

The difference between ``copy_files`` and ``copy_files#`` is the same as the
difference between the :doc:`/reference/actions/copy` and
:doc:`/reference/actions/copy#` actions: ``copy_files#`` inserts a line
directive referencing the original source file.
