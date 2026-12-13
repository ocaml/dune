***************
Instrumentation
***************

.. TODO(diataxis)

   Split between:

   - reference about ``(instrumentation)``
   - :doc:`howto/code-coverage`
   - specific reference about ``(instrumentation.backend)``

In this section, we'll explain how to define and use instrumentation backends
(such as ``bisect_ppx`` or ``landmarks``) so that you can enable and disable
coverage via ``dune-workspace`` files or by passing a command-line flag or
environment variable. In addition to providing an easy way to toggle
instrumentation of your code, this setup avoids creating a hard dependency on
the precise instrumentation backend in your project.

Specifying What to Instrument
=============================

.. versionadded:: 2.7

Dune instruments code only when its stanza requests an active backend. Add
an ``instrumentation`` field to a ``library``, ``library_parameter``,
``executable``, ``executables``, ``test``, ``tests``, or ``melange.emit``
stanza:

.. code:: dune

   (library
    (name ...)
    (instrumentation
     (backend <name> <args>)
     <optional-fields>))

The ``instrumentation`` settings are:

.. describe:: (backend <name> <args>)

   Names the instrumentation backend library. Any arguments after ``<name>``
   are passed to its PPX rewriter when the backend is active. This field is
   required.

   .. versionchanged:: 2.8
      You can pass arguments to the backend.

.. describe:: (deps <deps-conf list>)

   .. versionadded:: 2.9

   Specifies extra dependencies, such as a generated file that the rewriter
   reads. This field is optional. Dune applies these dependencies only when
   the backend is active. See :doc:`concepts/dependency-spec`.

Repeat ``instrumentation`` to support multiple backends. For example:

.. code:: dune

   (library
    (name foo)
    (modules foo)
    (instrumentation (backend bisect_ppx --bisect-silent yes))
    (instrumentation (backend landmarks)))

By default, neither backend instruments ``foo``. Activating ``bisect_ppx``
or ``landmarks`` adds that backend's PPX rewriter to the library's list of
rewriters.

You can't combine ``instrumentation`` with an action preprocessor or
``future_syntax``.

Enabling/Disabling Instrumentation
==================================

Activating an instrumentation backend can be done via the command line or the
``dune-workspace`` file.

Via the command line, it is done as follows:

.. code:: console

   $ dune build --instrument-with <names>

Here ``<names>`` is a comma-separated list of instrumentation backends. For
example:

.. code:: console

   $ dune build --instrument-with bisect_ppx,landmarks

This will instruct Dune to activate the given backend globally, i.e., in all
defined build contexts.

It's also possible to enable instrumentation backends via the
``dune-workspace`` file, either globally or for specific builds contexts.

To enable an instrumentation backend globally, type the following in your
``dune-workspace`` file:

.. code:: dune

   (lang dune {{latest}})
   (instrument_with bisect_ppx)

or for each context individually:

.. code:: dune

   (lang dune {{latest}})
   (context default)
   (context (default (name coverage) (instrument_with bisect_ppx)))
   (context (default (name profiling) (instrument_with landmarks)))

If both the global and local fields are present, the precedence is the same as
the ``profile`` field: the per-context setting takes precedence over the
command-line flag, which takes precedence over the global field.

Declaring an Instrumentation Backend
====================================

.. versionadded:: 2.7

To declare a library as an instrumentation backend, add the
``instrumentation.backend`` field to its ``library`` stanza:

.. code:: dune

   (library
    ...
    (instrumentation.backend
      (ppx <ppx-rewriter-name>)))

.. describe:: (ppx <ppx-rewriter-name>)

   Names the PPX rewriter that instruments the code. This field is required
   because Dune only supports PPX instrumentation. When the backend is
   active, Dune adds the rewriter to each stanza that requests the backend.

.. _bisect_ppx: https://github.com/aantron/bisect_ppx
.. _landmarks: https://github.com/LexiFi/landmarks
