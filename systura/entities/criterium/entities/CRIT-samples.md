# CRIT-samples Metric samples

Revision: 1

## Definition

A `:criterium/metrics-samples` entry groups individual observations by metric
path. A series preserves sample order. Its batch size states how many
evaluations a measurement represents.

## Boundary

A sample is not necessarily one evaluation. A batch of 100 evaluations
contributes one elapsed time observation, not 100 independent timings. Digest
summaries do not preserve this series.

## Identity rationale

Analyses of ordering, such as autocorrelation, require the series. A summary
of the value distribution cannot supply it.

## Kind labels

- data

## Source locators

- `bases/criterium/src/criterium/collect.clj`: `sample-maps->map-of-samples`
- `bases/criterium/src/criterium/collect_plan.clj`: `collected-data-map`, `batch-transforms`

## Relationships

### part-of CRIT-data-map evidence

Controlled runs store measurement samples under `:samples` and can retain
other phases under separate IDs.

### uses CRIT-metric

The metric definitions describe the series in `:metric->values`.

### uses CRIT-transforms

For batched timings the sample transform divides by the batch size to give
time per evaluation.
