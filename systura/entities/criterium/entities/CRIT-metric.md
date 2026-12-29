# CRIT-metric Metric definition

Revision: 1

## Definition

A metric definition identifies an observation by path and describes its type,
dimension, scale and label. For example, `[:elapsed-time]` identifies a time
in nanoseconds with a scale of `1e-9` for conversion to seconds.

## Boundary

A group can describe several values. The definition does not hold the
observations or specify how to capture them.

## Identity rationale

The path lets collectors, analyses and viewers identify the same quantity. Its
unit scale is distinct from a conversion from batch time to time per
evaluation.

## Kind labels

- data

## Source locators

- `bases/criterium/src/criterium/metric.clj`: `metric-config?`, `all-metric-configs`
- `bases/criterium/src/criterium/collector/metrics.clj`: `metrics`
