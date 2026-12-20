Profiling Dune
==============

.. TODO(diataxis)
   - reference: the CLI
   - howto: profiling a dune build

Dune writes detailed trace data about internal operations (such as command
timing) to ``_build/trace.csexp`` by default. Use ``--trace-file FILE`` to
write to a different location.

Traces From Actions
-------------------

Dune sets ``DUNE_ACTION_TRACE_DIR`` in the environment of every action. An
action can write trace events in canonical s-expression format to files in this
directory. After the action finishes, Dune adds these events to its own trace
and tags each one with the digest of the action in a ``digest`` field.

A ``dune`` process started by an action, for example in a cram test, uses this
variable. When it exits, it copies its trace into the directory, so its events
show up in the trace of the outer build. Errors from builds inside cram tests
then appear in ``dune trace cat``, even when the test expects them.

To keep only the events of the outer build, drop the events that have a
digest:

.. code:: console

   $ dune trace cat | jq 'select((.args.digest | type) != "string")'

To stop a cram test from sending its events to the outer build, unset the
variable in the test, or in a script listed in the ``setup_scripts`` field of
the :doc:`/reference/dune/cram` stanza:

.. code:: console

   $ unset DUNE_ACTION_TRACE_DIR

The inner ``dune`` then only writes its trace to its own ``_build`` directory.

Allocation Profiling
--------------------

On supported OCaml versions, enable sampled allocation profiles with
``DUNE_TRACE=+alloc``. Allocation summaries are included in the trace after
each build and when Dune exits.

The experimental ``DUNE_TRACE_ALLOC`` variable accepts a comma-separated list
of profiler settings:

.. code:: console

   $ DUNE_TRACE="+alloc" \
     DUNE_TRACE_ALLOC="rate=0.001,stack=20,top=100" \
     dune build

``rate`` is the number of samples per allocated word, ``stack`` is the maximum
recorded call-stack depth, and ``top`` is the maximum number of entries kept in
each ranking. Their defaults are ``0.0001``, ``10``, and ``10``. This
configuration is experimental and may change without notice.

Each summary records exact GC counter deltas for minor allocation, direct major
allocation, and promotion. The sampled heaps attribute those totals
approximately to code locations and include their sample counts.

Each sampled heap is ranked by exact call stack, allocation site, and inclusive
stack frame. The allocation-site view combines allocations at the same source
location that have different callers. If the youngest sampled frame has no
symbol, it uses the nearest symbolized frame in the stack. The inclusive-frame
view identifies subsystems responsible for allocations below them in the call
stack. Summing the samples in a truncated exact-stack or allocation-site
ranking and dividing by ``total_samples`` gives its displayed coverage.

Viewing Timeline Traces
-----------------------

To load traces into Chromium's ``chrome://tracing`` or Perfetto_, convert them
to Chrome trace format:

.. code:: console

   $ dune trace cat --chrome-trace > trace.json

.. _Perfetto: https://ui.perfetto.dev/
