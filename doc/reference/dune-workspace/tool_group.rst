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

      Optional when the group declares a single tool, in which case the group
      is named after that tool. Required otherwise. Two groups may not share a
      name. A group named after the package of a builtin dev tool, such as
      ``ocamlformat`` or ``ocaml-lsp-server``, replaces that dev tool.

   .. describe:: (tools <dep-specification> ...)

      The packages providing the tools, in the
      :token:`~pkg-dep:dep_specification` format used by ``depends``. At least
      one is required. A package declared in a group with ``lock_dir`` may
      not be declared in any other group. Otherwise a package may be declared
      at most once per inherited context.

   Exactly one of either ``lock_dir`` or ``inherit`` is required.

   .. describe:: (lock_dir ...)

      Solve the tools in isolation. Accepts the fields of the :doc:`lock_dir`
      stanza.

   .. describe:: (inherit ...)

      Solve the tools with the configuration of an existing context's lock
      directory, using the versions locked by that context for its compiler
      and the shared packages.

      .. describe:: (context <name>)

         Required. The :doc:`context` whose lock directory the tools are
         solved against. It must be a ``default`` context, not an ``opam`` one.

      .. describe:: (shared_packages <name> ...)

         Optional. The tools must use the versions locked by the inherited
         context of these packages, along with everything these packages
         depend on. At least one package is required when the field is present.
         The context's compiler is always shared.

``dune tools install <name> ...`` locks and builds the named groups, and
``dune tools install`` all of them. Each group's lock directory is written to
``_build/.dev-tools.locks/<name>``, and is solved again on every install.
``dune tools env`` makes the groups' executables available in ``PATH``. A group
that inherits a context is only usable from that context, so ``dune tools env``
leaves out the groups that inherit a context other than ``default``.

Example:

.. code:: dune

   (tool_group
    (name format)
    (tools ocamlformat ocp-indent)
    (lock_dir))

   (tool_group
    (name dev)
    (tools (ocaml-lsp-server (>= 1.27.0)) utop)
    (inherit (context default)))
