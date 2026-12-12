ocamllex
--------

``(ocamllex <names>)`` is shorthand for ``(ocamllex (modules <names>))``.
For each name, Dune generates a rule equivalent to:

.. code:: dune

    (rule
     (target <name>.ml)
     (deps   <name>.mll)
     (action (chdir %{workspace_root}
              (run %{bin:ocamllex} -q -o %{target} %{deps}))))

To use a different rule mode, use the long form:

.. code:: dune

    (ocamllex
     (modules <names>)
     (mode    <mode>))

The long form accepts the following fields:

.. describe:: (modules <names>)

   Lists the input files without the ``.mll`` extension. The list uses the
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

   Passes additional arguments to ``ocamllex``. The flags use the
   :doc:`/reference/ordered-set-language` and support
   :doc:`/concepts/variables`.
   By default, Dune passes no additional arguments. Available since Dune 3.25.

For example, ``-ml`` generates an OCaml-based automaton instead of using the
built-in automata interpreter:

.. code:: dune

    (ocamllex
     (modules lexer)
     (flags -ml))
