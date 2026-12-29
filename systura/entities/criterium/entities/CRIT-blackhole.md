# CRIT-blackhole Blackhole

Revision: 1

## Definition

The blackhole gives a value a use that the optimiser cannot discard. The
harness can release references that the blackhole retains.

## Boundary

Consumption serves the measurement harness. It does not record a metric or
preserve a result for the caller.

## Identity rationale

The harness needs a common way to expose input cells before timing and consume
unwanted results during timing.

## Kind labels

- contract

## Source locators

- `bases/criterium/src/criterium/util/blackhole.clj`: `consume`, `evaporate`
- `bases/criterium/src/criterium/measured/impl.clj`: `measured-expr-fn`
