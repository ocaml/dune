ocamlyacc
---------

``(ocamlyacc <names>)`` is shorthand for ``(ocamlyacc (modules <names>))``.
For each name, Dune generates a rule equivalent to:

.. code:: dune

    (rule
     (targets <name>.ml <name>.mli)
     (deps    <name>.mly)
     (action  (chdir %{workspace_root}
               (run %{bin:ocamlyacc} %{deps}))))

To use a different rule mode, use the long form:

.. code:: dune

    (ocamlyacc
     (modules <names>)
     (mode    <mode>))

The long form accepts the following fields:

.. describe:: (modules <names>)

   Lists the input files without the ``.mly`` extension. The list uses the
   :doc:`/reference/ordered-set-language` and defaults to the empty set.
   Since Dune 3.22, both forms support :doc:`/concepts/variables` and
   ``:include`` in the module list.

.. describe:: (mode <mode>)

   Sets the :ref:`rule mode <modes>` for the generated files. Defaults to
   ``standard``.

.. describe:: (enabled_if <blang expression>)

   Enables the rules only when the :doc:`/reference/boolean-language`
   expression is true. Defaults to ``true``. Available since Dune 1.4.

.. describe:: (flags <flags>)

   Passes additional arguments to ``ocamlyacc``. The flags use the
   :doc:`/reference/ordered-set-language` and support
   :doc:`/concepts/variables`.
   By default, Dune passes no additional arguments. Available since Dune 3.25.

For example, to pass ``-q`` to ``ocamlyacc``:

.. code:: dune

    (ocamlyacc
     (modules parser)
     (flags -q))
