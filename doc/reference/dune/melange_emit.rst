melange.emit
------------

The ``melange.emit`` stanza generates JavaScript files from entry-point
modules and their Melange library dependencies. Unlike an
:doc:`executable` stanza, it has no linking step.

Enable the extension with ``(using melange 1.0)`` in ``dune-project``.
Then add this stanza to a ``dune`` file:

.. code:: dune

   (melange.emit
    (target <target>)
    <optional-fields>)

See :doc:`/melange` for setup instructions and the :ref:`melange.emit
example <melange-emit>` for the generated files.

The only required field is:

.. describe:: (target <target>)

   Names the output directory in the build tree, relative to the stanza's
   directory. Use a single, nonempty directory name, not a path. You cannot
   nest a ``melange.emit`` stanza inside another stanza's target directory.
   See the :ref:`target directory layout <target>`.

The following fields are optional:

.. describe:: (alias <alias-name>)

   Attaches the generated JavaScript for the stanza and its libraries,
   along with copies of runtime dependencies, to the named alias instead
   of ``@melange``. Dune always attaches these targets to
   :doc:`/reference/aliases/all`, which :doc:`/reference/aliases/default`
   depends on unless overridden.

.. describe:: (module_systems <module_systems>)

   Selects one or more JavaScript module systems. The default is
   ``commonjs`` with the ``.js`` extension.

   - ``commonjs`` generates `CommonJS modules
     <https://nodejs.org/api/modules.html>`_ using ``require`` and
     ``module.exports``.
   - ``esm`` generates `JavaScript modules
     <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Guide/Modules>`_
     using ``import`` and ``export``. The older name ``es6`` is accepted but
     deprecated with ``(using melange 1.0)``.

   Each entry is a module system name (for ``.js``) or a pair
   ``(<module_system> <extension>)``. Write the extension without a leading
   dot. Extensions must be unique within the stanza. For example,
   ``(module_systems commonjs (esm mjs))`` produces CommonJS files ending in
   ``.js`` and ES modules ending in ``.mjs``.

.. describe:: (modules <modules>)

   Selects the modules to compile using the
   :doc:`/reference/ordered-set-language`. The default, ``:standard``,
   selects all modules in the stanza's directory, including those generated
   by rules. Melange-specific files take precedence: for example, Dune uses
   ``foo.melange.ml`` instead of ``foo.ml`` if both exist.

   Module names need not start with an uppercase letter. For example,
   ``(modules :standard \ foo)`` excludes ``Foo``.

.. describe:: (modules_without_implementation <modules>)

   Lists modules that have an interface (``.mli`` or ``.rei``) but no
   implementation (``.ml`` or ``.re``). As in a :doc:`library` stanza,
   this field does not add modules to ``modules``. If you specify
   ``modules`` explicitly, include these modules there too.

.. describe:: (libraries <library-dependencies>)

   Lists the libraries to depend on. Each must support the ``melange``
   mode. You can use library names, as in ``(libraries foo pkg.bar)``,
   and ``select`` forms, but not ``re_export``. See
   :doc:`/reference/library-dependencies`.

.. describe:: (root_module <module>)

   Generates a module containing aliases for the libraries listed in
   ``libraries``. This lets you refer to a library even if a local module
   shadows it.

.. describe:: (allow_overlapping_dependencies)

   Allows external dependencies to overlap with libraries in the workspace,
   as in a :doc:`library` stanza.

.. describe:: (package <package>)

   Associates the stanza with a package defined in the current project.
   Dune passes its name to ``melc`` as the JavaScript package name for
   the stanza's modules.

.. describe:: (runtime_deps <paths-to-deps>)

   Copies runtime assets such as CSS, images, fonts, or JavaScript files
   into the target directory alongside the generated JavaScript. Use
   file dependencies from :doc:`/concepts/dependency-spec`, for example
   ``(runtime_deps ./path/to/file.css (glob_files_rec ./fonts/*))``.

.. describe:: (emit_stdlib <bool>)

   By default (``true``), Dune adds the ``melange`` library as a dependency
   and emits the standard library and runtime JavaScript files. Set this
   field to ``false`` to omit the implicit dependency.

.. describe:: (promote <options>)

   Copies generated JavaScript and runtime assets back to the source tree.
   The options are the same as for the :ref:`rule promote mode <promote>`.
   With ``(promote (until-clean))``, ``dune clean`` removes the promoted
   files. See :ref:`promotion with Melange <melange_promote>`.

.. describe:: (preprocess <preprocess-spec>)

   Specifies how to preprocess source files. The default is
   ``no_preprocessing``. See :doc:`/reference/preprocessing-spec`.

.. describe:: (preprocessor_deps <deps-conf list>)

   Specifies extra dependencies for the preprocessor, for example a
   generated file it reads. See :doc:`/concepts/dependency-spec`.

.. describe:: (instrumentation (backend <name> <args>) ...)

   Requests :doc:`/instrumentation` of the stanza's modules when the named
   backend is enabled. Arguments are optional. Use ``(deps <deps-conf list>)``
   for extra dependencies needed by the backend. Repeat ``instrumentation``
   to request multiple backends.

.. describe:: (lint <preprocess-spec>)

   Specifies how to lint source files when building
   :doc:`/reference/aliases/lint`. The default is ``no_preprocessing``.
   See :ref:`lint-field`.

.. describe:: (compile_flags <flags>)

   Passes flags to ``melc`` using the :doc:`/reference/ordered-set-language`,
   including ``(:include ...)`` forms. The default, ``:standard``, inherits
   flags from the environment (see :doc:`env`). For example, use
   ``(compile_flags :standard -w +a)`` to add flags rather than replace them.

.. describe:: (enabled_if <blang expression>)

   Enables the stanza by default. If the expression evaluates to ``false``,
   Dune does not build the stanza's JavaScript files. See
   :doc:`/reference/boolean-language`.
