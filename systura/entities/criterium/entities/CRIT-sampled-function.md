# CRIT-sampled-function Sampled function

Revision: 1

## Definition

A sampled function measures calls from the application and adds selected
observations to a t-digest for each metric. It returns the expression value
from the collector.

## Boundary

The wrapper updates summaries rather than retaining each call. It cannot
replay the original sequence of observations.

## Identity rationale

This wrapper serves applications that need distribution estimates but do not
need individual call records.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/sampled_fn.clj`: `SampledFn`, `sample-fn`, `sample-map`

## Relationships

### provides CRIT-sampler

The wrapper exposes the current digests and can replace them with empty ones.

### uses CRIT-collector

Each application call supplies the inputs for a single evaluation.
