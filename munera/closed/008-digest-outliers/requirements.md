# Digest outlier counts, filtering and printing

A user who analyses sampled calls must be able to reconcile each printed
estimate with the observations excluded from that metric's statistics.
[Scope and limits](scope.md) apply throughout. Use nonempty compressed
[digests](../../../systura/entities/criterium/entities/CRIT-digest.md)
whose metrics cover the same calls. The original weight `W` of each digest
counts observations, one per [sampled call][contracts].

## 1. Count the observations that flagged centroids represent

For each selected quantitative metric path, keep `:outliers` as the
classification by centroid index. In `:outlier-counts`, report the sum of
the centroid weights in each of `:low-severe`, `:low-mild`, `:high-mild`
and `:high-severe`. An absent class has count zero. Keep `:num-samples`
on the outlier entry equal to `W`, before filtering. Neither batch size
nor evaluation count scales these numbers.

**Acceptance — [Count](scope.md) and [analysis contracts][contracts].**

- Run quantiles, outliers and stats through `bench/analyze` on the
  [user's compressed case](task-decisions.md). Include flagged centroids
  of weight greater than one. Compare each count with the weights at the
  indices in that class. For example, if the 14 flagged centroids weigh
  105 of 10,000, the total is 105 and `:n` is 9,895.
- Check distinct results for two paths with the same population. Use
  selected metrics, custom entry IDs and a batch size greater than one.
  Preserve the source links and [task 006 provenance](../../open/006-analysis-provenance/task-decisions.md):
  check actual sample and quantile inputs, and a requested `:medcouple`
  against effective and reported `:tukey`.
  Missing required samples or quantiles still fail.

## 2. Exclude exactly the classified centroids

The [digest filter](../../../components/stats/src/criterium/stats/t_digest/merging_digest.clj)
`filter-outliers` and digest stats must retain precisely the unflagged
centroids. The sum of the four counts must equal `W - :n` for that path.
The existing digest statistics apply to the retained weights and values
on the stats input scale.

**Acceptance — [Filter](scope.md) and [CRIT-analysis, CRIT-data-map and CRIT-transforms][contracts].**

- With distinct quartiles, retain means at both mild fences. Classify
  means at or beyond either severe fence as severe. Check mild and severe
  weights separately in each tail. Compare retained weights and means,
  `:n`, extrema, weighted mean, variance, sigma and three-sigma bounds
  with the unflagged population.
- With equal quartiles and a nonconstant tail, expect no flags, four
  zeros and full statistics including the tail. Stats also remain
  unfiltered without an outlier entry or for a path absent from it.
  Preserve the actual input roles, including absence of an optional source.
- Reuse one classification for positive times with an outlier
  and for the corresponding log stats. Both exclude the same observations
  and retain the same weight. Check the log statistics against the retained
  log values, not a selection by time fences on the log scale.

## 3. Accept unbatched digest stats under instrumentation

[Validation at the source](project-decisions.md#validation-at-the-source)
requires a valid sampled-function result to reach the report without
invented batch metadata.

**Acceptance.** With the [Kaocha hooks](../../../tests.edn) active, analyse
nonempty `sampler/samples-map` data without `:batch-size` or `:num-samples`.
Check that `->stats-map` accepts the derived entry and `stats` can read it,
including with custom IDs. Check `W` against the number of sampled calls.
Accept a positive integer batch size for either source.

Through the instrumented analysis path, reject raw samples with a missing
or nil batch size. For either source, reject zero, negative and non-integer
batch sizes. Both stats helpers must accept an absent or nil batch size on
a standalone result and reject any non-nil value that is not a positive integer.

## 4. Print the same estimate

For each metric with a positive total, the `:print` `:outlier-counts` view
must show the metric, Tukey method, total excluded and original `W`, then
each positive class with its count. Each percentage is `100 × count / W`,
including the total. Omit zero rows and print nothing for a zero total.

**Acceptance — [Print](scope.md) and [CRIT-viewer and CRIT-views][contracts].**

- Pass the actual analysis result to `bench/view`, including a custom
  outlier ID. Check the text for digest numeric values, including a
  `:num-samples` value of type double, weighted totals and individual
  classes with different counts. Check each percentage at the existing
  display precision. Check the zero cases too.
- A valid report must not interrupt a subsequent view or the final flush.
  Rely on [existing dispatch, shared data and return behaviour][contracts].
- Protect raw classification, filtering and printed output, including
  integer counts and optional medcouple detail, against `analyse_test.clj`
  and `print-outlier-count-test`.

[contracts]: project-decisions.md
