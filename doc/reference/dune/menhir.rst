menhir
------

A ``menhir`` stanza is available to support the Menhir parser generator.

To use Menhir in a Dune project, the language version should be selected in the
``dune-project`` file. For example:

.. code:: dune

  (using menhir 3.0)

This will enable support for Menhir stanzas in the current project. If the
language version is absent, Dune will automatically add this line with the
latest Menhir version once a Menhir stanza is used anywhere.

The basic form for defining menhir_ parsers (analogous to :doc:`ocamlyacc`)
is:

.. code:: dune

    (menhir
     (modules <parser1> <parser2> ...)
     <optional-fields>)

The stanza accepts the following fields:

.. describe:: (modules <names>)

   Lists the input files without the ``.mly`` extension. The list uses the
   :doc:`/reference/ordered-set-language` and defaults to the empty set.
   Since Dune 3.22, it supports :doc:`/concepts/variables` and ``:include``.
   By default, Menhir generates a separate parser for each input file.

.. describe:: (merge_into <base_name>)

   Combines the input files into a single parser named ``<base_name>`` using
   Menhir's ``--base`` option. The base name must be a nonempty filename
   without directory components.

.. describe:: (mode <mode>)

   Sets the :ref:`rule mode <modes>` for the generated files. Defaults to
   ``standard``.

.. describe:: (enabled_if <blang expression>)

   Enables the rules only when the :doc:`/reference/boolean-language`
   expression is true. Defaults to ``true``. Available since Dune 1.4.

.. describe:: (flags <flags>)

   Passes additional arguments to Menhir using the
   :doc:`/reference/ordered-set-language`. The default, ``:standard``, uses
   the flags from :doc:`env`. If you specify ``--cmly`` directly in this
   field, Dune adds the ``.cmly`` file containing the grammar and automaton
   to the rule's targets.

.. describe:: (infer <bool>)

   Enables type inference. Available and enabled by default since version 2.0
   of the Menhir extension. Earlier versions disable type inference.

.. describe:: (explain <blang expression>)

   Generates a ``.conflicts`` file explaining parser conflicts when the
   :doc:`/reference/boolean-language` expression is true. Available since
   version 3.0 of the Menhir extension, which enables conflict explanations
   by default unless overridden in :doc:`env`. Use ``(explain false)`` to
   disable them for this stanza. It has no effect if ``--only-tokens``
   is passed.

.. _menhir: https://gitlab.inria.fr/fpottier/menhir
