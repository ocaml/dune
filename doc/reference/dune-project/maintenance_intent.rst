maintenance_intent
------------------

.. _maintenance_intent:
.. describe:: (maintenance_intent <strings>)

   .. versionadded:: 3.18

   Specify the `opam maintenance intent <https://github.com/ocaml/opam-repository/blob/master/governance/policies/archiving.md#specification-of-the-x--fields-used-in-the-archiving-process>`__.

   Valid for all packages defined in the current Dune project. May be overriden
   by the per-package field (see :doc:`package`).

   Enclose the keywords ``none``, ``latest`` and ``any`` in parentheses and
   quote the whole pattern, as in ``"(none)"`` or ``"1.(latest)"``.

   .. versionchanged:: 3.27

      Dune rejects these keywords without parentheses. Earlier versions of
      the Dune language treat them as ordinary version components.

   Example:

   .. code:: dune

      (maintenance_intent "(latest)")
