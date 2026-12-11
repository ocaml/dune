.. _rpc:

********
Dune RPC
********

.. TODO(diataxis)

   This one could be split into :doc:`reference/dune-libs` for the API part and
   a how-to guide which is missing.

Starting from dune 3.0, dune's watch mode also runs an RPC server. This is a
general mechanism introduced to integrate with various dune functionality. Some
use cases we have in mind are:

- Text editors that would like to receive dune's error reporting
- In the future, custom actions that need to communicate with dune

There's no fixed scope for RPC, and we encourage users to submit requests to
cover more functionality.

The purpose of this documentation is to explain how RPC works, and how to
connect to it as a client. More concrete information such as what requests are
available is in Dune_rpc_

`dune-rpc` library
==================

We provide a client library ``dune-rpc`` to make it easy to write clients. The
library has a versioned interface and we guarantee to maintain its stability.
The library documentation describes the guarantees in more detail.

RPC clients written with this library are guaranteed to work for all versions of
the RPC server greater than it. In other words, a client using version ``X``
will work with all servers ``>= X``. However, it will not work with any servers
``< X``.

The library contains a client implementation parameterised over a concurrency
monad. The ``dune-rpc-lwt`` package provides an instantiation of the RPC client
defined in ``dune-rpc`` using lwt_ to implement the concurrency monad.
It is of course possible to instantiate the dune RPC client using alternative
concurrency implementations.


The ``dune-rpc`` library provides an API to do the following:

- Initialise an RPC session over a channel
- Send RPC requests and notifications
- Handle notifications received from the server
- Definitions of available requests, notifications, and their associated types.
- Subscribe to streams of build progress events

`Here <rpc_client_example_>`_ is an example of a simple Dune RPC client that
uses the ``dune-rpc`` and ``dune-rpc-lwt`` packages.

Connecting
==========

To connect to Dune's RPC server, it needs to be started in watch mode. There
are two ways of doing this:

- Run ``dune build --passive-watch-mode`` to start an RPC server which will
  listen for requests without starting a build by itself...
- Or run ``dune build --watch`` to start a build server that rebuilds the
  project's default target when source files change and *also* starts an RPC
  server that listens for requests.

Then ``dune rpc build .`` will connect to it, trigger a build, and report
status.

Status Line
===========

With ``progress`` display enabled, the server's status line includes
``[rpc N]`` while RPC clients are connected, where ``N`` is the number of
clients. A command whose build is forwarded to the server displays
``Connected to RPC server`` in its own status line. ``dune monitor`` connects
as an RPC client and displays the server's build-rule progress, running job
count, and diagnostics.

The interactive monitor uses Unicode decorations by default. Use
``dune monitor --ascii`` for ASCII frames, separators, progress bars and
scrollbars instead. This changes only monitor-owned decorations: paths,
diagnostics and other user text retain their Unicode characters. Progress
bars use ``#`` for full cells, ``+`` for a partial cell and ``.`` for remaining
work; scrollbars use ``#`` for the thumb and ``.`` for the track. Scrolling
and mouse controls are unchanged. This option has no effect on ``--plain``
or on the plain output selected when the monitor is not in a terminal.

See :doc:`reference/config/display` for a description of all status-line
components.

.. _lwt: https://github.com/ocsigen/lwt
.. _Dune_rpc: https://github.com/ocaml/dune/blob/main/otherlibs/dune-rpc/v1.mli
.. _rpc_client_example: https://github.com/ocaml/dune/tree/main/otherlibs/dune-rpc-lwt/examples/rpc_client
