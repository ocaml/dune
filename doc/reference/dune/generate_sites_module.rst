generate_sites_module
---------------------

.. versionadded:: 2.8

Dune proposes some facilities for dealing with :ref:`sites<sites>` in a program.
The ``generate_sites_module`` stanza will generate code for looking up the
correct locations of the sites' directories and for loading plugins. It works
after installation with or without the relocation mode, inside Dune rules, and
when using Dune executables. For promotion, it works only if the generated
modules are solely in the executable (or library statically linked) promoted;
generated modules in plugins won't work.

Enable the extension with ``(using dune_site 0.1)`` in ``dune-project``.

.. code:: dune

   (generate_sites_module
    (module <name>)
    <facilities>)

.. describe:: (module <name>)

   Required. Names the OCaml module that Dune generates in the directory
   containing the stanza.

The following optional fields select the facilities to generate:

.. describe:: (sourceroot)

   Adds ``val sourceroot: string option``. For local builds, this contains the
   value of ``%{workspace_root}``. A tool can use it to find a local
   configuration file when run with ``dune exec`` or after promotion. After
   installation, the value defaults to ``None``.

   The generated code also recognizes the ``DUNE_SOURCEROOT`` environment
   variable as a fallback when no source root was embedded in the module. Dune
   sets this variable to the workspace root when it sets up the runtime
   environment for sites. In Dune rules, prefer the ``%{workspace_root}`` or
   ``%{project_root}`` variables when you need the source tree location.

.. describe:: (relocatable)

   Adds ``val relocatable: bool``, which indicates whether the binary was
   installed in relocatable mode.

.. describe:: (sites <package> ...)

   Adds ``val <site>: string list`` to the ``Sites`` submodule for each site
   defined by the listed packages. The identifier starts with a lowercase
   letter and the value lists the site's directories. If the identifier is an
   OCaml keyword, possibly followed by underscores, Dune appends an underscore.

.. describe:: (plugins (<package> <site>) ...)

   Adds a submodule to ``Plugins`` for each listed site. Dune also generates
   the ``Sites`` entries for the listed packages. The submodule uses the
   capitalized ``Sites`` identifier and has the following signature:

   .. code:: ocaml

      module type S = sig
        val paths: string list
        (** return the locations of the directory containing the plugins *)

        val list: unit -> string list
        (** return the list of available plugins *)

        val load_all: unit -> unit
        (** load all the plugins and their dependencies *)

        val load: string -> unit
        (** load the specified plugin and its dependencies *)
      end

The generated module is a dependency on the library ``dune-site``, and if the
facilities ``(plugins ...)`` are used, it is a dependency on the library
``dune-site.plugins``. Those dependencies are not automatically added to the
library or executable which use the module (cf. :ref:`plugins`).
