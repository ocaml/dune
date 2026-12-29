# How to Customize Developer Tools

The package management support in Dune has a feature for installing developer
tools. These tools are useful for working on the code of the project but not
necessary for the deployment of the code. Examples of such tools include
[utop](https://github.com/ocaml-community/utop), the [OCaml LSP
server](https://github.com/ocaml/ocaml-lsp) or
[ocamlformat](https://github.com/ocaml-ppx/ocamlformat).

In general these tools do not require any specific configuration: Dune will
lock and install a compatible version of the tool depending on its availability
in the repositories of the project, by default
[opam-repository](https://github.com/ocaml/opam-repository).

:::{note}
The configuration of developer tools is in an
*experimental* state. It is possible that before stabilizing the configuration
format might be changed. This document solely documents the current state of
the configuration with no guarantees about future compatibility.

In case you encounter issues please [open an
issue](https://github.com/ocaml/dune/issues) in the Dune issue tracker.
:::

However, in some cases it might be necessary to override the configuration of
the developer tool. This might for example be if a special fork of the
tool is to be used, if a specific version should be picked or if additional
constraints are required.

Developer tools are configured with the {doc}`tool_group stanza
</reference/dune-workspace/tool_group>`. A group named after the package of a
developer tool replaces the default configuration of that tool. A group with a
single tool is named after its package unless it has a `name` field.

## A trivial example

Thus the potentially simplest configuration for a customized config for
ocamlformat is this definition in `dune-workspace`:

```{code-block} dune
(lang dune 3.26)
(using unreleased 0.1)
(pkg enabled)

(tool_group
 (tools (ocamlformat (executables ocamlformat))))
```

The `executables` field lists the programs that the package provides. Dune needs
it to find `ocamlformat` when formatting.

## Adding more customization

The `lock_dir` field of the group accepts the fields of the {doc}`lock_dir
stanza </reference/dune-workspace/lock_dir>`. Thus a more complete example which
exercises a lot of useful options to configure a custom ocamlformat can look
like this `dune-workspace` configuration:

```{code-block} dune
(lang dune 3.26)
(using unreleased 0.1)
(pkg enabled)

(repository
 (name oxcaml)
 (url "git+https://github.com/oxcaml/opam-repository"))

(pin
 (name ocamlbuild)
 (url "git+https://github.com/Sudha247/ocamlbuild#oxcaml+dune")
 (package
  (name ocamlbuild)
  (version 0.15.0+ox)))

(tool_group
 (tools (ocamlformat (executables ocamlformat)))
 (lock_dir
  (pins ocamlbuild)
  (constraints
   (ocaml-lsp-server (= 1.19.0+ox))
   (ocaml-variants (= 5.2.0+ox)))
  (repositories overlay oxcaml upstream)))
```

It specifies that the lock tool should use a pinned version of `ocamlbuild` as
well as custom repositories in a specific order (adding the `oxcaml` repository
in between the repositories that are defined out of the box). Constraints are
added on the versions of other packages to be selected for building
ocamlformat.

:::{seealso}
{doc}`/reference/dune-workspace/tool_group`.
  Reference for the `tool_group` stanza.

{doc}`/reference/dune-workspace/lock_dir`.
  Reference for the `lock_dir` stanza, documenting all possible customization
  options.
:::
