# Digest outliers: implementation plan

A user must be able to subtract retained weight `:n` from original weight
`W` and find the same total in the report. Use the [design](design.md)
and run the [steps](steps.md) in order. Start with validation because
`transform-log` can omit batch metadata even for a batched digest.

## 1. Analyse sampled calls without a batch

In `development/src/criterium/schema.clj` and `schema/instrument.clj`,
apply the [batch rules](project-decisions.md#validation-at-the-source) to
**the selected entry**. Extend the `metric->values` input check for both
raw types. Register `metric->digest` with a narrow batch check. Do not use
the full digest schema: `sampled_fn.clj` supplies a nil `:source-id`.
Change only the batch field of the shared stats schema. Keep generic type
checks, the production data and dependencies unchanged.

In `schema_test.clj` and `schema/instrument_test.clj` under `development/test/criterium`,
cover the following cases in `batch-validation-test`. Vary just the batch field on valid data.

| Boundary | Absent or nil | Positive integer | Zero, negative or non-integer |
| --- | --- | --- | --- |
| Raw `metric->values`, including collected samples | Reject | Accept | Reject |
| Digest `metric->digest` | Accept | Accept | Reject |
| Standalone `->stats-map` and `stats`, each | Accept | Accept | Reject |

Check validation exceptions, not arbitrary failures. Use `bench/analyze`
with custom IDs for both sources, including a transform that would drop
an invalid digest batch. Check that an unused entry does not decide the
result. In `selected-batch-test`, run stats before quantiles and outliers so
`:n` still counts all calls. Check the original weight and view return in 4b.

## 2. Count classified observations

In `bases/criterium/src/criterium/analyse/digest_samples.clj`, change
`digest-outliers` to add the whole weight at each flagged index to its
class instead of incrementing by one. Keep four integer counts, the sparse
index map, thresholds and existing publication of `:num-samples`.

In `analyse/digest_samples_test.clj` under `bases/criterium/test/criterium`,
run quantiles, outliers and stats in order through `bench/analyze`:

- Use `compressed-outlier-counts-test` for the [10,000-call case](task-decisions.md) at batch 1. Require a
  flagged weight above one. Sum the original weights by class independently.
  At `3854e00a`, 14 indices weigh 105. Expect 9,895 retained for that
  weight, not a fixed layout or exact agreement with raw outliers.
- Use `selected-outlier-paths-test` for two quantitative paths with different tails over the same calls
  and batch size above one. Check nested results, exclusion of unselected
  paths and `W` without batch or evaluation scaling. Follow `:calls` → `:q`
  → `:bad`. Check source links and [provenance](../../open/006-analysis-provenance/task-decisions.md):
  actual sample and quantile paths, selected IDs, requested `:medcouple`,
  effective and reported `:tukey`. Missing required inputs must still fail.

## 3. Reconcile statistics on both scales

In `components/stats/src/criterium/stats/t_digest/merging_digest.clj`,
make `filter-outliers` retain the ordered complement of the flagged indices.
Check the existing per-path call in `digest_samples.clj`. Compression with
an empty buffer preserves indices. Do not sort, merge, reclassify or change
compatibility exports. Keep both passes linear in centroid count, without
expanding observations or building a second index set.

Use `filter-outliers-test` in `util/t_digest/merging_digest_test.clj` for
the direct filter checks. Extend the analysis tests from 2 for stats.
Compare the retained vector directly with original records. Check weight,
extreme means, compression settings and empty buffers. For stats, calculate
weighted mean and squared deviations independently from the complement.
Check `:n`, extrema, sample variance (divide by `:n - 1`), sigma and both
three-sigma bounds. Use tolerances for floating results, exact weights for
`sum(counts) = W - :n`. Sum input centroid weights for `W` on each scale.

- Fence fixture checked with `bench/analyze` at `3854e00a`: take
  `[-5 -4 -2 -2 -2 -1]`, 24 twos, 24 fours and `[7 8 8 8 8 10 11 11 11 11]`.
  Quartiles 2 and 4 give counts 2, 3, 4, 5 from low severe to high severe.
  Keep -1 and 7, exclude -4 and 10 as severe. Expect 50 of 64 retained.
- With twenty twos and one eight, expect nil flags, four zeros and full
  stats. Return the original digest for nil or empty flags. Also check
  missing entry versus missing path: both keep all observations, but only
  the former omits the outliers input from provenance.
- Reuse `:bad` on the positive compressed case and its `transform-log`
  result. Check identical retained indices and weight, but calculate log
  stats from log means. Check that log stats name the log source.

## 4. Print and verify the exclusion

In `viewer/print/core.clj`, format whole doubles locally in
`print-outlier-count`, including `W`, totals and class counts. Use original
numbers for percentages. Leave `report`, dispatch and error handling alone.

In `viewer/print/core_test.clj`, use `digest-outlier-report-test` to pass results from 2–3 to `bench/view`
with `:print`, default and custom `:outliers-id :bad`. Check label, Tukey,
integer total and denominator, and each positive class. Assert that the
input `:num-samples` is a double. Also exercise whole double class counts
directly at the printer. Compare `100 × count / W`
at `%.3g` for totals and `%2.4f` for classes. Check omitted rows and complete
silence separately. Exercise a later view on the same map and one final
`flush-viewer`; check truthy return and map fallback. Run `analyse_test.clj`
and `print-outlier-count-test` for raw classification, filtering, integer
text and optional medcouple detail.

Run 4b in a fresh focused Kaocha process with [hooks](../../../tests.edn).
Other tests in `schema/instrument_test.clj` can leave wrappers disabled.
Keep the new cases independent of test order: preserve active hooks and
restore the previous state if a test must enable instrumentation. Verify
`instrumented?` on both helpers during the run. Do not depend on timing noise to produce
outliers: the fixed fixtures prove positive output.

## Coverage

[Requirements](requirements.md) and design §1 map to 2–3, §2 to 3, §3 to
1 and 4b, §4 to 4. The [project decisions](project-decisions.md) on sampling,
analysis and provenance apply to 1–3 and 4b; viewer rules apply to 4.
All slices form one [fix](scope.md). No acceptance item is deferred. No
new namespace, collection, compression, quantile, graph or other analysis
or viewer change is planned.
