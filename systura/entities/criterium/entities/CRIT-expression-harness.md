# CRIT-expression-harness Expression measurement harness

Revision: 1

## Definition

The harness factors an expression into input preparation and a timed batch. It
retains the first evaluation result and consumes subsequent results so that
the JVM cannot discard unused work.

## Boundary

The harness times the loop, including input reads. It does not select the
batch size. `measured/callable` uses plain argument bindings rather than the
opaque reads of `measured/expr`.

## Identity rationale

The way the harness protects an expression against compiler optimisation can
change without changing the Measured contract.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/measured.clj`: `expr`
- `bases/criterium/src/criterium/measured/impl.clj`: `measured-expr*`, `measured-expr-fn`

## Relationships

### returns CRIT-measured

`measured/expr` constructs a subject for later invocation.

### uses CRIT-input-barrier

The generated loop reads eligible arguments through cells on each evaluation.

### uses CRIT-blackhole

The loop consumes results after the first and releases retained references
after timing.
