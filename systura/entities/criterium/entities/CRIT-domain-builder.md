# CRIT-domain-builder Domain builder

Revision: 1

## Definition

The builder runs each implementation across the product of the input axes. It
adds the implementation key to the coordinates and uses earlier measurements
to estimate time budgets for later runs.

## Boundary

The builder collects results. It can repeat a run when the projected time
differs from its budget. It does not select a complexity model.

## Identity rationale

The same set of runs can support several comparisons. Changing how the builder
schedules them need not change the domain representation.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/domain/builder.clj`: `domain-builder`, `estimate-limit-time-s`
- `bases/criterium/src/criterium/domain.clj`: `domain-expr`

## Relationships

### uses CRIT-measured

Each implementation supplies a subject for the current coordinate.

### calls CRIT-benchmark

The builder invokes `bench-measured` for each run.

### uses CRIT-last-bench

The builder reads `:data` after the run instead of using its return value.

### returns CRIT-domain

The result groups the retained data by coordinate and implementation.
