# CRIT Criterium benchmarking

## Purpose

Identify what controls a measurement, what evidence it retains and which
parts of Criterium can reuse that evidence. Use these boundaries to decide
where a change belongs. For example, a new metric changes what the collector
can observe. A new viewer changes how the user sees results.

## Subject

Criterium 0.5.x for Clojure on the JVM. The initial definitions describe the
source at `76a1e18e` in this repository.

## Scope

- [Benchmark execution](entities/CRIT-benchmark.md) combines a plan with a
  [Measured](entities/CRIT-measured.md). [Collection](entities/CRIT-collection.md)
  covers one-shot sampling and sampling with JIT warmup.
- [Samplers](entities/CRIT-sampler.md) record calls or events that the
  application controls.
- [Analysis](entities/CRIT-analysis.md) and [views](entities/CRIT-views.md)
  share a [data map](entities/CRIT-data-map.md). A [domain](entities/CRIT-domain.md)
  groups results from different runs for comparison.
- [Allocation tracing](entities/CRIT-allocation-trace.md) can supplement a
  benchmark. [Call tracing](entities/CRIT-call-graph.md) runs separately.

The model stops at the contracts for measurement, data and reporting. It
excludes the legacy `criterium.core` API, individual statistical algorithms,
viewer layouts, native agent internals, build tools and runtime instances.
See the separate [flow model](../../flows/criterium/model.md) for how the
default benchmark derives its reports.

## Membership criteria

Include a contract that different implementations share, a data format that
passes between operations, or an operation that can change independently of
its inputs and consumers. Keep individual options, metrics, analysis methods
and report formats as examples in the relevant definition.
