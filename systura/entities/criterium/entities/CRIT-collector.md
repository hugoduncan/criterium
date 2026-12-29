# CRIT-collector Metric collector

Revision: 1

## Definition

A collector runs observation stages around a terminal stage that invokes the
subject. It captures observations in an array and converts them to a sample
map in a separate step.

## Boundary

The collector handles one batch at a time. It does not decide how many batches
to run or aggregate their statistics.

## Identity rationale

Separating capture from conversion lets controlled sampling defer map
construction. A function wrapper can instead request the map immediately.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/collector.clj`: `collector`, `collect-array`, `transform`, `collect`
- `bases/criterium/src/criterium/collector/fns.clj`: `elapsed-time`, `elapsed-time-only`

## Relationships

### accepts CRIT-collector-config

Construction resolves the stages and terminal into a pipeline.

### accepts CRIT-measured

The terminal invokes the subject with supplied state and an evaluation count.

### uses CRIT-metric

The pipeline carries definitions for the selected metrics. Both elapsed time
terminals measure time, but `:elapsed-time-only` discards the expression
value.
