# CRIT-benchmark Benchmark execution

Revision: 1

## Definition

`bench-measured` runs a prepared subject under a resolved plan. It collects
measurements, applies the requested analyses and views, saves the result and
returns the value at the configured path.

## Boundary

The usual return path selects the expression value in `:samples`. For
`:kindly` the default selects viewer output. Neither default asks for the
complete saved run.

## Identity rationale

Expression benchmarks and domain builders share the same execution procedure
but use different parts of the result.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/bench.clj`: `bench-measured`, `return-value`

## Relationships

### accepts CRIT-bench-plan

The plan selects the collection strategy, reporting steps and return path.

### accepts CRIT-measured

The caller supplies the code to time and its input preparation.

### calls CRIT-collection

`collect-data-map` supplies the initial data map.

### uses CRIT-allocation-trace

With `:with-allocation-trace`, an extra invocation can supply records before
analysis.

### calls CRIT-analysis

`analyze` applies the plan to the collected data.

### calls CRIT-views

`view` supplies the output stored under `:viewer`.

### uses CRIT-last-bench

The runner saves the plan and data before it selects the return value.
