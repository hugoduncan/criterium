# CRIT-call-graph Call graph profiling

Revision: 1

## Definition

`criterium.call-graph/bench` traces method calls during expression evaluation.
It presents the observed call hierarchy, saves the trace results separately
and returns the expression value.

## Boundary

When starting a new trace, the agent wrapper runs the expression once before
tracing and again while tracing. Call counts describe observed paths, not
elapsed time samples. This operation does not run a benchmark collection plan.

## Identity rationale

Call paths explain which methods ran. They require different evidence and a
different execution procedure from a timing benchmark.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/call_graph.clj`: `bench-call-graph`, `last-bench`
- `bases/criterium/src/criterium/analyse/call_graph.clj`: `most-called`

## Relationships

### uses CRIT-agent

A new trace requires an attached agent and no active call trace. The wrapper
can return a nil tree.

### uses CRIT-analysis

The shared pipeline applies the call graph analysis specifications to a map
that starts with `:call-tree`.

### uses CRIT-views

The shared view pipeline presents the analysed tree. The call graph API keeps
its own last result.
