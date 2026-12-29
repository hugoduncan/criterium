# CRIT-digest Digest samples

Revision: 1

## Definition

A `:criterium/digest` entry associates each selected metric path with a
compressed distribution. A consumer can estimate quantiles from the
distribution.

## Boundary

The digest does not retain sample order or individual identities. For example,
outlier analysis uses symmetric thresholds instead of the skew adjustment
available with raw samples.

## Identity rationale

The representation determines which analyses remain possible after
aggregation.

## Kind labels

- data

## Source locators

- `bases/criterium/src/criterium/sampled_fn.clj`: `sample-map`
- `bases/criterium/src/criterium/analyse/digest_samples.clj`: `digest-outliers`
- `bases/criterium/src/criterium/util/t_digest.clj`

## Relationships

### uses CRIT-metric

The entry carries metric definitions to interpret the summaries in
`:metric->digest`.
