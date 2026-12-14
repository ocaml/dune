env
---

The ``env`` stanza allows one to modify the environment. The syntax is as
follows:

.. code:: dune

     (env
      (<profile1> <settings1>)
      (<profile2> <settings2>)
      ...
      (<profilen> <settingsn>))

Dune uses the first entry that matches the selected build profile. For
example, to set ``LOG_LEVEL`` to ``debug`` in the ``dev`` profile and
``info`` in all other profiles, put this in your ``dune`` file:

.. code:: dune

   (env
    (dev (env_vars (LOG_LEVEL debug)))
    (_   (env_vars (LOG_LEVEL info))))

The ``_`` entry matches any profile, so put it last. The ``env`` stanza
provides settings, not profile declarations. You can select any valid profile
name on the command line or in ``dune-workspace``.

Fields supported in ``<settings>`` are:

.. describe:: (flags <flags>)
              (ocamlc_flags <flags>)
              (ocamlopt_flags <flags>)
              (melange.flags <flags>)

   Specify compilation flags. See :doc:`/concepts/ocaml-flags` for details,
   including the deprecated ``melange.compile_flags`` field.

.. describe:: (link_flags <flags>)

   Specifies flags to pass to OCaml when linking an executable. See the
   :ref:`executables stanza <shared-exe-fields>`.

.. describe:: (c_flags <flags>)
              (cxx_flags <flags>)

   Specify compilation flags for C and C++ stubs, respectively. See
   :doc:`library` for more details.

.. describe:: (env_vars (<var1> <val1>) ... (<varN> <valN>))

   Adds variables to the environment used by build commands and ``dune exec``.
   The ``env_vars`` spelling is available since Dune 3.24. The dashed spelling
   ``env-vars`` is also supported for compatibility.

.. describe:: (menhir_flags <flags>)

   Specifies flags for Menhir stanzas. Version 3.0 of the Menhir extension
   replaced this field with ``menhir`` (see below).

.. describe:: (menhir (flags <flags>) (explain <blang expression>))

   Specifies the Menhir settings. See :doc:`menhir` for more details. This
   field was introduced in version 3.0 of the Menhir extension.

.. describe:: (js_of_ocaml <settings>)
              (wasm_of_ocaml <settings>)

   Configure the ``js`` and ``wasm`` modes, respectively. See
   :ref:`jsoo-field` and :ref:`wasmoo-field` for details. Both fields accept
   the following settings:

   .. describe:: (flags <compiler-flags>)

      Specifies flags for compilation.

   .. describe:: (build_runtime_flags <flags>)

      Specifies flags for building the runtime.

   .. describe:: (link_flags <linker-flags>)

      Specifies flags for linking.

   .. describe:: (compilation_mode <mode>)

      Selects ``whole_program`` or ``separate`` compilation.

   .. describe:: (sourcemap <mode>)

      .. versionadded:: 3.17

      Use ``no`` to disable source maps or ``inline`` to generate them.
      For JavaScript, ``inline`` embeds the source map at the end of the
      generated file. JavaScript also accepts ``file`` to write a separate
      ``.map`` file next to it. For Wasm, ``inline`` puts source maps in
      the ``.bc.wasm.assets`` directory.

   .. describe:: (runtest_alias <alias-name>)

      Specifies the alias under which :ref:`inline_tests` and tests
      (:ref:`tests-stanza`) run for this mode.

   .. describe:: (enabled_if <blang expression>)

      .. versionadded:: 3.17

      Controls whether the mode is enabled. Both modes are enabled by
      default.

.. describe:: (binaries <binaries>)

   Adds binaries to the command search path. An entry of the form
   ``(<filepath> as <name>)`` makes ``<filepath>`` available as ``<name>``.
   For instance, in a ``(run <name> ...)`` action, ``<name>`` will resolve to
   this file path. You can also write just the file path, in which case the
   name will be inferred from the basename of ``<filepath>`` by dropping the
   ``.exe`` suffix, if it exists. For example, ``(binaries bin/foo.exe
   (bin/main.exe as bar))`` adds the commands ``foo`` and ``bar`` to the
   search path.

.. describe:: (inline_tests <state>)

   Sets the value of ``%{inline_tests}``, which the inline test framework
   reads, to ``enabled``, ``disabled``, or ``ignored``. The default is
   ``disabled`` for the ``release`` profile and ``enabled`` otherwise.
   This field has been available since Dune 1.11.

.. describe:: (odoc <fields>)

   Passes options to ``odoc``. See :ref:`odoc-options` for more details.

.. describe:: (rocq <rocq_fields>)

   Passes options to Rocq. See :ref:`rocq-env` for more details.

.. describe:: (formatting <settings>)

   Configures automatic formatting in the current directory subtree. See
   :doc:`/reference/dune-project/formatting`.

.. describe:: (bin_annot <bool>)

   Controls whether to generate ``.cmt`` and ``.cmti`` files in the current
   directory subtree. Defaults to ``true``.

.. describe:: (bin_annot_cms <bool>)

   Controls whether OxCaml generates ``.cms`` and ``.cmsi`` files in the
   current directory subtree. Defaults to ``true`` with OxCaml and has no
   effect with other compilers. To set this field, add ``(using oxcaml 0.1)``
   to ``dune-project``.
