tool_group
==========

.. warning::

   This stanza is unreleased and a work in progress. It may change without
   notice.

Declares developer tools that are managed by Dune's package management but are
not dependencies of the project, such as ``ocamlformat`` or
``ocaml-lsp-server``.

To enable the stanza, add ``(using unreleased 0.1)`` :doc:`extension
</reference/dune-project/using>` to your ``dune-workspace`` file.

.. describe:: (tool_group ...)

   .. describe:: (name <string>)

      The name of the group, used to install it with ``dune tools install
      <name>``. Two groups may not share a name. Optional when the group
      declares a single tool: the group is then named after that tool's
      package. A group named after the package of a builtin dev tool, such as
      ``ocamlformat`` or ``ocaml-lsp-server``, replaces that dev tool.

   .. describe:: (tools <tool> ...)

      The packages providing the tools. At least one is required. A package
      declared in a group with ``lock_dir`` may not be declared in any other
      group. Otherwise a package may be declared at most once per inherited
      context.

      Each tool is a :token:`~pkg-dep:dep` as in ``depends``, optionally
      followed, inside the parentheses, by the executables the package
      provides: ``(<name> <constraint>? (executables <string> ...))``. These
      executables are runnable via ``dune tools exec <executable>``, which
      locks and builds the group first if needed, and ``dune exec
      <executable>``, which only builds the package providing it.
      Executables that are not listed can only be run through ``dune tools
      env``.

   At most one of ``lock_dir`` or ``inherit`` may be given. Without either,
   the group behaves as with an empty ``(lock_dir)``.

   Tools are solved from the opam repositories of the project's lock directory,
   unless the ``lock_dir`` field sets its own ``repositories``. If this lock
   directory is in the source tree, they use the versions of the repositories
   that it records: locking the project again with ``dune pkg lock`` updates
   them.

   .. describe:: (lock_dir ...)

      Solve the tools of the group together, on their own: the solution does
      not depend on the packages of the project or of any context's lock
      directory, and the tools are usable from every context. Accepts the
      fields of the :doc:`lock_dir` stanza, which configure this solve.

   .. describe:: (inherit ...)

      Solve the tools against an existing context's lock directory, with its
      configuration. The tools are built with exactly the same compiler as the
      context and use the versions it locked for the ``shared_packages``. The
      tools are only usable from that context.

      .. describe:: (context <name>)

         Required. The :doc:`context` whose lock directory the tools are
         solved against. It must be a ``default`` context, not an ``opam`` one.

      .. describe:: (shared_packages <name> ...)

         Optional. Packages of the context, besides its compiler, that are
         installed with the tools at their locked versions, along with
         everything they depend on. At least one package is required when the
         field is present.

Example:

.. code:: dune

   (tool_group
    (tools odig))

   (tool_group
    (name format)
    (tools ocamlformat ocp-indent)
    (lock_dir (constraints (ocamlformat (= 0.27.0)))))

   (tool_group
    (name dev)
    (tools
     (ocaml-lsp-server (>= 1.27.0) (executables ocamllsp))
     (utop (executables utop)))
    (inherit
     (context default)
     (shared_packages ppxlib)))

With this workspace:

- ``dune tools install format`` locks and builds ``ocamlformat`` and
  ``ocp-indent``. Groups are solved again when their inputs change, such as
  this stanza or the opam repositories.
- ``dune tools install odig`` installs the first group, named after its only
  tool.
- ``dune tools install`` installs all three groups.
- ``dune tools exec utop`` locks and builds the ``dev`` group if needed, then
  runs ``utop``.
- ``eval $(dune tools env)`` puts all their executables in ``PATH``. A group
  inheriting a context other than ``default`` would be left out.
