lock_dir
========

.. warning::

   :doc:`Dune Package Management </explanation/package-management>` is not
   final yet and the configuration options are subject to change.

This stanza configures the lock directory settings for the current workspace.
For the default workflow no configuration is necessary, but the defaults can be
changed if desired.

.. describe:: (lock_dir ...)

   .. versionadded:: 3.13

   Configures a specific lock directory to be created or used.

   .. describe:: (path <string>)

      The location in the source tree where the lock directory will be
      created or read from. If not specified defaults to ``dune.lock``.

   .. describe:: (repositories <name list>)

      The repositories to be used for finding a package solution, specified
      in priority order. ``:standard`` expands to ``overlay``, ``relocatable``,
      and ``upstream``, in that order.

      Additional repositories can be defined using the
      :doc:`/reference/dune-workspace/repository` stanza.

   .. describe:: (solver_env ...)

      The environment that is injected into the solver when creating the lock
      directory.

      It consists of a sequence of ``(<name> <value>)`` pairs.

   .. describe:: (unset_solver_vars <name list>)

      A list of variables that are used in solving that are deliberately unset
      even if the solver could provide bindings for them.

      The variables here cannot overlap with those defined in ``solver_env``.

   .. describe:: (qualifiers <qualifier list>)

      .. versionadded:: 3.26

      The list of enabled qualifiers. Supported qualifiers are ``with-test``,
      ``with-doc`` and ``with-dev-setup``. These qualifiers determine whether
      the qualified dependencies (see :token:`~pkg-dep:filter`) are included in
      the lock for the local packages. Qualifiers that are not listed are disabled.

      If this field is absent, ``with-test`` is enabled, ``with-doc`` is
      disabled and ``with-dev-setup`` is enabled if the project's
      ``(lang dune)`` is 3.26 or later, disabled otherwise.

      This field cannot be combined with any of these variables in
      ``solver_env`` or ``unset_solver_vars``.

   .. describe:: (pins <name list>)

      .. versionadded:: 3.15

      Define which pins are enabled for this particular lock dir. See
      :doc:`/reference/dune-workspace/pin` for details on how to define pins.

   .. describe:: (version_preference <string>)

      Can be one of:

      - ``newest`` (default): The solver will pick the newest available
         version of a package that satisfies the constraints.
      - ``oldest``: The solver will pick the lowest version that will satisfy
         the constraints

   .. describe:: (constraints <dep-specification>)

      Adds additional solver constraints that are passed to the solver. Follows
      the :token:`~pkg-dep:dep_specification` format.

      .. note::

         Names introduced through ``constraints`` are not considered
         dependencies and not added to the lockfile. They exist solely to add
         additional constraints if the packages to which the constraint is
         applied are selected and don't do anything otherwise.

   .. describe:: (depopts <name list>)

      .. versionadded:: 3.19

      Defines which optional package names (``depopts``) the solver should
      include when attempting to find a solution for the project.

   .. describe:: (solve_for_platforms <platform list>)

      .. versionadded:: 3.20

      The solver finds a package solution for each of these platforms when
      creating the lock directory. Each platform consists of a sequence of
      ``(<name> <value>)`` pairs, as in ``solver_env``.

      If not specified defaults to:

      .. code:: dune

         (solve_for_platforms
          ((arch x86_64) (os linux))
          ((arch arm64) (os linux))
          ((arch x86_64) (os macos))
          ((arch arm64) (os macos)))

      Building on a platform that is not listed here will fail. To support
      another platform, add it to this list and run ``dune pkg lock`` again.

      On Windows, also give the distribution and family, because opam packages
      differ between Cygwin and MSYS2:

      .. code:: dune

         (solve_for_platforms
          ((arch x86_64)
           (os win32)
           (os-distribution cygwin)
           (os-family windows)))
