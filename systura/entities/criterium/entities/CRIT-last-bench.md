# CRIT-last-bench Last benchmark result

Revision: 1

## Definition

The last benchmark result pairs the resolved plan with the data map after
viewing. `criterium.bench/last-bench` returns this pair, or nil before the
first save.

## Boundary

A new save replaces the previous pair. This is not a run history. The call
graph API has a separate result store.

## Identity rationale

A caller can retrieve the evidence for a run even when the benchmark returns
only a value from the expression.

## Kind labels

- data

## Source locators

- `bases/criterium/src/criterium/bench.clj`: `last-bench`, `bench-measured`
- `bases/criterium/src/criterium/bench/impl.clj`: `last-bench!`

## Relationships

### uses CRIT-bench-plan

`:bench-plan` records the settings that governed the run.

### uses CRIT-data-map

`:data` retains the measurements, analysis entries and viewer output.
