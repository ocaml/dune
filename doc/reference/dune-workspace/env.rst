env
---

The ``env`` stanza can be used to set the base environment for all contexts in
this workspace. This environment has the lowest precedence of all other ``env``
stanzas. The syntax for this stanza is the same as Dune's
:doc:`../dune/env` stanza, with one restriction: in ``dune-workspace``, the
``binaries`` field requires Dune language 3.2 or later and does not support
variables. This also applies to ``env`` fields in :doc:`context` stanzas.
