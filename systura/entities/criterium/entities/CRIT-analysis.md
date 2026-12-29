# CRIT-analysis Analysis pipeline

Revision: 1

## Definition

An analysis pipeline resolves ordered specifications into operations on a data
map. Each step receives the result of the previous step. For example, outlier
classification can read quantiles that an earlier step added.

## Boundary

An analysis selects its inputs and output ID. It can leave the map unchanged
when optional evidence is absent. The pipeline does not choose what to
display.

## Identity rationale

The user can change the statistics or analyse retained data without changing
how Criterium measures the subject.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/bench.clj`: `analyze`
- `bases/criterium/src/criterium/benchmark.clj`: `->analyse`
- `bases/criterium/src/criterium/analyse.clj`: `quantiles`, `outliers`, `allocation-summary`
- `bases/criterium/src/criterium/analyse/methods.clj`: `quantiles`

## Relationships

### accepts CRIT-data-map

The selected steps determine which entries must be present.

### returns CRIT-data-map

The result makes derived entries available to later analyses and views.

### uses CRIT-samples

Methods for raw observations can use individual values and their order.

### uses CRIT-digest

Digest methods estimate quantities such as quantiles without reconstructing
individual observations.

### uses CRIT-allocation-trace

Allocation analyses read the trace when present. Its absence is not evidence
of zero allocations.
