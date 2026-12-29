# Digest outliers: count and remove the same observations

For each selected metric, the printed total must equal `W - :n`. `W` is
original observation weight. `:n` is retained weight. Use one classification
for both operations. The estimate concerns whole centroids, not the unknown
positions of individual calls.

## Inherited contracts

Follow the [project decisions](project-decisions.md) and [scope](scope.md).
Each digest entry maps metric paths (nonempty keyword vectors) to nonempty
compressed digests of the same calls. Each ordered centroid has a mean and
a positive whole observation weight, stored as doubles. Neither batch size
nor evaluation count multiplies weight. One digest's `sample-count` therefore
supplies `:num-samples` for the entire outlier entry, before filtering.
Keep collection, compression, quantiles and raw analysis unchanged. No new
project policy is needed.

## Task decisions

### Classify once and sum weights — [requirements §1](requirements.md)

Keep `bench/analyze` step order, selection and keyword IDs. For each selected
quantitative path, `digest-outliers` uses that path's quartiles and existing
Tukey classifier. Keep the four thresholds and the sparse `:outliers` map
from zero-based centroid index to class. Store each metric result nested at
its path under the entry's `:outliers`.

For quartiles 2 and 4, means in `[-1, 7]` stay. Means at or below -4 are
`:low-severe`; those at or above 10 are `:high-severe`. The open intervals
`(-4, -1)` and `(7, 10)` give `:low-mild` and `:high-mild`. Coincident fences
mean no flags, even with a tail. Preserve the existing nil classification
in that case.

Start `:outlier-counts` with four integer zeros. For each flagged index,
add the corresponding centroid's weight to its class as an observation
count. Keep integer counts: Clojure map equality distinguishes `1` from
`1.0`. Counting indices instead loses weight. In the
[compressed example](task-decisions.md),
14 indices represent 105 high-severe observations; 9,895 remain. Verify against actual
weights, not a fixed layout or the raw count.

Keep source links and [provenance](../006-analysis-provenance/task-decisions.md)
at publication. For example, quantiles `:q` read `:calls`; outliers `:bad`
record inputs `:samples [:calls]` and `:quantiles [:q]`. Preserve requested
`:medcouple`, effective `:tukey` and `:tukey` reported per path, and selected metric IDs.
Missing required samples or quantiles still raise an error. Do not publish
a substitute result.

### Filter by index — §2

`merging-digest/filter-outliers` takes the compressed stats digest and the
metric result. Scan the centroid vector in order. Keep exactly the
indices absent from the classification. Do not sort, merge or reclassify.
Correcting the low fence alone would still lose the equal-quartile tail and
could discard every log value against time fences.

Return the original digest for both nil and empty index maps. Stats also use it when the
outlier entry or metric path is absent. Otherwise retain the original centroid
records in a vector, sum their weights and use their extreme means as minimum
and maximum. Keep compression settings and empty buffers. The flagged and
retained indices partition the vector, so the four counts sum to `W - :n`.
Counting and filtering take linear time in centroid count and need no copy
of the observations or second index set.

Use existing digest statistics on this population: weighted mean, sample
variance with divisor `:n - 1`, sigma and mean ± three sigma. For positive
times, `transform-log` changes means but preserves order and weights.
The log entry need not carry `:num-samples`.
Reuse `:bad` for both scales. Log stats use the retained log means and name
the log samples as source. Record the outliers input only when the entry
exists, even if it lacks a particular path. Indices do not identify centroids
in unrelated or recompressed distributions.

### Validate where the source is known — §3

Apply the [validation policy](../../../design/validation.md) through the
existing development instrumentation. Check the selected entry at the
sample accessor, not every entry in the data map. These accessors see the
source before a transform can drop batch metadata. When `:calls` is selected,
an invalid batch on the unused `:samples` entry must not prevent analysis.

| Instrumented boundary | `:batch-size` |
| --- | --- |
| `metric->values` (raw, including `:criterium/collected-metrics-samples`) | Required positive integer |
| `metric->digest` | Absent, nil or positive integer |
| `->stats-map` and `stats` (shared stats schema) | Absent, nil or positive integer |

Treat nil as no digest batch. Reject invalid values by validation exception.
Keep generic type predicates and unrelated fields unchanged. A stats entry
alone cannot distinguish sources. Do not infer one from provenance, add
tags, invent a batch size or introduce production validation dependencies.

### Print the estimate — §4

The `:print` `:outlier-counts` view uses its `:outliers-id` option (default
`:outliers`) to read the shared result. Sum the four counts per metric. For
a positive sum, print the label, total, original `W` and method, then only
positive classes. Otherwise print nothing. Format whole double counts,
including `W`, as longs at the three `%d` arguments. Keep raw integers and optional
medcouple detail unchanged. Use the original numbers for `100 × count / W`
(`%.3g` total, `%2.4f` per class).

Leave `report`, other viewers and dispatch alone. Subsequent views receive
the same map. Flush once at the end and return its truthy result or the map.
Do not catch unrelated output errors or retry partial output.

## Acceptance checks

- **§§1–2:** Through `bench/analyze`, check two selected paths with distinct
  results, custom IDs and batch size above one. Compare class weights with
  the flagged indices. Independently check the filter vector and all stats
  against the complement, including fence ties, no flags and the log case.
- **§3:** With Kaocha hooks active, follow real `sampler/samples-map` data
  without batch or count metadata through both helpers and `bench/view`.
  Compare `W` with calls. Check the table including zero, negative and
  non-integer controls. This [evidence](implementation.md) is due at
  implementation.
- **§4:** Pass the analysis result to `bench/view` with `:outliers-id :bad`.
  Check unequal class counts, percentages, silence, a later view and flush.
  Preserve raw classification, filtering and text in `analyse_test.clj`
  and `print-outlier-count-test`.
