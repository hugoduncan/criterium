# CRIT-measured Measured

Revision: 1

## Definition

A Measured pairs input preparation with a timed invocation. Given input state
and an evaluation count, the invocation returns the elapsed time in
nanoseconds for the batch and an expression value.

## Boundary

Controlled runs request state before timing. Warmup can use a separate state
generator and otherwise uses the regular one. A wrapper for an application
call can supply state directly and restrict the count to one.

## Identity rationale

Collectors can time expressions, callables and generated inputs without
knowing how to construct or invoke the subject.

## Kind labels

- contract
- data

## Source locators

- `bases/criterium/src/criterium/measured.clj`: `measured`, `args`, `warmup-args`, `invoke`, `callable`
- `bases/criterium/src/criterium/measured/impl.clj`: `Measured`
