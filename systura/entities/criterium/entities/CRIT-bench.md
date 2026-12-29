# CRIT-bench Expression benchmark

Revision: 1

## Definition

`criterium.bench/bench` lets a caller benchmark an expression in its local
context. It separates the clock and warmup input options from the options for
the run.

## Boundary

The macro prepares the subject and the plan. The benchmark runner controls
execution and selects the return value.

## Identity rationale

A caller with a prepared Measured can bypass expression handling without
changing the benchmark procedure.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/bench.clj`: `bench`, `options->bench-plan`

## Relationships

### uses CRIT-expression-harness

The expansion wraps the expression with `measured/expr` and passes on
`:time-fn` and `:warmup-args-fn`.

### uses CRIT-bench-plan

The expansion resolves the remaining options with `options->bench-plan`.

### uses CRIT-benchmark

The expanded form delegates the run to `bench-measured`.
