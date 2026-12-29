# CRIT-instrumented-function Instrumented function

Revision: 1

## Definition

An instrumented function measures each call with the arguments that the
application supplies. It retains the sample map for each call and returns the
expression value from the collector.

## Boundary

The application controls call order and frequency. Installing a wrapper on a
Var is optional. The wrapper does not warm up the function or repeat it to
form a batch.

## Identity rationale

Retaining observations makes the sequence of calls available for later
analysis, at a storage cost that grows with the number of calls.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/instrument_fn.clj`: `InstrumentedFn`, `instrument-fn`
- `bases/criterium/src/criterium/instrument.clj`: `instrument!`, `uninstrument!`

## Relationships

### provides CRIT-sampler

The wrapper exposes raw metric samples and can clear them.

### uses CRIT-collector

Each call supplies its arguments as state for a single evaluation.
