mdx
---

.. versionadded:: 2.4

MDX is a tool that helps you keep your markdown documentation up-to-date by
checking that its code examples are correct. When setting an MDX stanza, the MDX
checks are automatically attached to the ``runtest`` alias of the stanza's
directory.

See `MDX's repository <https://github.com/realworldocaml/mdx>`__ for more
details.

You can define an MDX stanza to specify which files you want checked.

Note that this feature is still experimental and needs to be enabled in your
``dune-project`` with the following ``using`` stanza:

.. code:: dune

  (using mdx 0.4)

.. note:: Version ``0.2`` of the stanza requires mdx ``1.9.0``. Version ``0.4``
   of the stanza requires mdx ``2.3.0``.


The syntax is as follows:

.. code:: dune

  (mdx <optional-fields>)

Where ``<optional-fields>`` are:

.. describe:: (files <globs>)

   Specifies the files MDX checks as a list of globs (see the
   :ref:`Glob language specification <glob>`). The default is ``*.md *.mld``
   as of version ``0.4`` of the stanza and ``*.md`` in earlier versions.

.. describe:: (deps <deps-conf list>)

   Specifies the dependencies of your documentation code blocks. See
   :doc:`/concepts/dependency-spec` for more details.

.. describe:: (preludes <prelude> ...)

   Specifies the prelude files to pass to MDX. Each ``<prelude>`` is either a
   bare filename or ``(env <name> <file>)`` to load ``<file>`` only in the
   MDX environment named ``<name>``. See
   `MDX's documentation <https://github.com/realworldocaml/mdx>`__ for more
   details on preludes.

.. describe:: (libraries <libraries>)

   Specifies the libraries to link statically into the MDX test executable.

.. describe:: (enabled_if <blang expression>)

   Works the same way as the corresponding field of :doc:`library`.

.. describe:: (package <package>)

   Specifies which package to attach this stanza to, as in a ``rule`` stanza.
   When you pass ``-p``, Dune ignores ``mdx`` stanzas attached to another
   package. This field is separate from ``packages``, which specifies
   dependencies.

.. describe:: (locks <lock-names>)

   Specifies the locks to hold while running the tests. See
   :doc:`/concepts/locks` for more details.

Upgrading from Version 0.1
~~~~~~~~~~~~~~~~~~~~~~~~~~

Version 0.2 of the stanza requires MDX 1.9.0 or later. If you see
``ocaml-mdx: unknown command `dune-gen'``, upgrade MDX.

.. describe:: (packages <package> ...)

   Deprecated in version 0.2. To declare package dependencies, use ``deps``
   instead. For example, replace ``(packages foo bar)`` with
   ``(deps (package foo) (package bar))``.

Use ``libraries`` to link libraries directly into the test executable instead
of adding ``#require`` directives to documentation code blocks.
