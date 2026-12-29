# CRIT-transforms Value transforms

Revision: 1

## Definition

Paired functions convert between the stored sample scale and the scale a
consumer needs. A derived entry can name its source so that a consumer can
compose the conversions along that chain.

## Boundary

The pair `:sample->` and `:->sample` supports conversions such as batch
normalisation and reversal of a log transform. A metric definition supplies
the physical unit scale separately.

## Identity rationale

A statistic from transformed samples needs its conversion history. The numeric
value and metric name alone do not identify the scale.

## Kind labels

- contract

## Source locators

- `bases/criterium/src/criterium/util/helpers.clj`: `get-transforms`, `transform-sample->`, `transform->sample`
- `bases/criterium/src/criterium/collect_plan.clj`: `batch-transforms`
- `bases/criterium/src/criterium/analyse.clj`: `transform-log`
