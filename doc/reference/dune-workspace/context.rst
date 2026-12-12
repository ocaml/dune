context
-------

The ``(context ...)`` stanza declares a build context. Each context builds the
same sources with a different configuration and stores its artefacts in a
separate subdirectory of ``_build/``. This is useful for cross compilation or
building against multiple lock directories or opam switches.

By default, Dune uses a single context called ``default`` with artifacts in
``_build/default/``. There are two kinds of context: ``(default ...)`` for a
regular build context, or ``(opam ...)`` to use an opam switch.

.. note::

   Despite its name, the ``(default ...)`` field of the ``context`` stanza
   specifies what we call the **regular context**, which is named this way to
   avoid confusion with the default context name.

.. code:: dune

    (context
     (default
      <optional-fields>))

.. code:: dune

    (context
     (opam
      (switch <opam-switch-name>)
      <optional-fields>))

``<optional-fields>`` common to both context types are:

.. describe:: (name <name>)

   Names the subdirectory within ``_build`` where Dune stores this context's
   build artifacts. The name defaults to ``default`` for a regular context and
   to the switch name for an opam context.

.. describe:: (merlin)

   Instructs Dune to use this build context for Merlin.

.. describe:: (generate_merlin_rules)

   .. versionadded:: 3.16

   Instructs Dune to generate Merlin rules for this context, even if it is not
   the one selected via ``(merlin)``.

.. describe:: (profile <profile>)

   Sets the profile for this :term:`build context`. This takes precedence over
   the command-line option ``--profile``.

.. describe:: (env <env>)

   Sets the environment for this context. This field has the same options as
   the :doc:`/reference/dune/env` stanza, subject to the restrictions of the
   workspace :doc:`env` stanza, and takes precedence over the latter.

.. describe:: (toolchain <findlib_toolchain>)

   .. versionadded:: 1.5

   Sets a ``findlib`` toolchain for the context.

.. describe:: (host <host_context>)

   .. versionadded:: 1.10

   Specifies a different context to build binaries that run on the host
   machine, such as preprocessors. If you specify ``host``, omit ``targets``
   or set it to ``(targets native)``. See :ref:`cross-compilation` for more
   information.

.. describe:: (targets <target> ...)

   Specifies targets for :ref:`cross-compilation`. The default is ``native``.
   Each target is either a name or a list of fields, as in:

   .. code:: dune

      (targets native ((name windows) (target_exec wine)))

   .. describe:: (name <target-name>)

      Specifies the target name. Required in the list form.

   .. describe:: (target_exec <program> <args> ...)

      .. versionadded:: 3.22

      Specifies a wrapper program and optional arguments for running binaries
      built for this target. The ``native`` target cannot use this field.

.. describe:: (paths (<var> <value>) ...)

   .. versionadded:: 1.12

   Sets the values of ``PATH``-like variables in this context. If you modify
   ``PATH`` itself, Dune uses its value to resolve workspace binaries,
   including the compiler and related tools. Dune also passes these variables
   to any program it launches. Specify each value using the
   :doc:`/reference/ordered-set-language`. Relative paths are interpreted with
   respect to the workspace root. See :ref:`finding-root`.

.. describe:: (instrument_with <instrumentation_backend> ...)

   .. versionadded:: 2.7

   Turns on instrumentation for the context. See :doc:`/instrumentation` for
   more information.

.. describe:: (disable_dynamically_linked_foreign_archives <bool>)

   .. versionadded:: 2.0

   If ``true``, disables Dune's default behavior of building and installing
   dynamically linked foreign archives (e.g., ``dll*.so``), so bytecode
   executables are built with all foreign archives statically linked into the
   runtime system.

.. describe:: (cms_cmt_dependency <mode>)

   With ``(using oxcaml 0.1)`` in ``dune-workspace``, controls whether OxCaml
   compilation depends on annotation files from other modules. Use ``cms`` for
   ``.cms`` and ``.cmsi`` files, ``cmt`` for ``.cmt`` and ``.cmti`` files, or
   ``none`` (the default) for neither. Dune adds these dependencies only when
   the corresponding annotations are enabled and compilation is not opaque.

``<optional-fields>`` specific to ``(context (default ...))`` are:

.. describe:: (lock_dir <path>)

   Selects the lock directory for this context when Dune package management
   is enabled. The default is ``dune.lock``. See the
   :doc:`/reference/dune-workspace/lock_dir` stanza for configuration options.

   Instead of a fixed path, you can use ``cond`` to select the first path
   whose condition matches. If no condition matches, Dune uses the optional
   final ``default`` case or reports an error if it is absent.

   .. code:: dune

      (lock_dir
       (cond
        ((= %{system} linux) dune.linux.lock)
        (default dune.lock)))

Fields specific to ``(context (opam ...))`` are:

.. describe:: (switch <opam-switch-name>)

   Specifies the opam switch to use for this context. This field is required.

.. describe:: (root <opam-root>)

   Specifies the opam root. By default, Dune uses the opam root defined by
   the environment in which ``dune`` is run, usually ``~/.opam``.

Merlin reads compilation artifacts, and it can only read the compilation
artifacts of a single context. Usually, you should use the artifacts from the
``default`` context, and if you have the ``(context default)`` stanza in your
``dune-workspace`` file, that is the one Dune will use.

For rare cases where this is not what you want, you can force Dune to use a
different build context for Merlin by adding the field ``(merlin)`` to this
context.
