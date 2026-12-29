# CRIT-argument-generation Generated arguments

Revision: 1

## Definition

Argument generation uses test.check generators to prepare related inputs. A
caller can control the size and seed and use earlier generated values in later
bindings.

## Boundary

`arg-gen/measured` prepares a subject with generated arguments.
`arg-gen/args-fn` supplies an input generator alone, for example to vary
warmup while keeping measurement inputs fixed.

## Identity rationale

The input distribution can change independently of the timed expression and
the collection plan.

## Kind labels

- operation

## Source locators

- `bases/arg-gen/src/criterium/arg_gen.clj`: `measured*`, `args-fn*`

## Relationships

### returns CRIT-measured

The `measured` form combines input generation with the timed body. The
`args-fn` form does not.
