toplevel
--------

The ``toplevel`` stanza defines a custom OCaml toplevel. For example, this
stanza creates ``tt.exe`` with the ``str`` library loaded at startup:

.. code:: dune

   (toplevel
    (name tt)
    (libraries str))

To build and run it from the directory containing the ``dune`` file:

.. code:: console

   $ dune exec ./tt.exe

.. describe:: (name <name>)

   Required. Dune builds ``<name>.exe``. The name must be a nonempty
   filename without directory components. Neither ``.`` nor ``..`` is valid.

.. describe:: (libraries <library names>)

   Lists additional libraries to load at startup. The list is empty by
   default. It accepts only library names, not ``select`` or ``re_export``
   forms.

.. describe:: (preprocess <preprocess-spec>)

   Both ``(pps ...)`` and ``(staged_pps ...)`` apply PPX rewriters to
   toplevel input. They use the same syntax as in :doc:`library`.
   The default is ``no_preprocessing``. The ``toplevel`` stanza does not
   support ``action``, ``future_syntax``, or ``per-module``.
