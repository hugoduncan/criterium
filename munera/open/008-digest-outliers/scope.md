# Digest outlier counts, filtering and printing

A user who analyses sampled calls needs to see how many observations the
statistics exclude. Today the digest report counts flagged centroids, not
what they represent. The filter also keeps low mild outliers, and the print
view can fail before the user sees the result.

## One correction before graph task 007

For each selected metric, make the digest estimate by side and severity
agree with the observation weight removed from statistics. Print the total
and severity counts and their percentages of the original observation
weight. Do not promise the raw count. See the [user's case](task-decisions.md).

- **Count.** In `analyse/digest_samples.clj`, use the weight of each
  classified centroid. Keep the centroid indices distinct from counts.
  [CRIT-digest](../../../systura/entities/criterium/entities/CRIT-digest.md)
  retains no individual identities. The [bench flow](../../../systura/flows/criterium/model.md)
  describes raw [sample positions](../../../systura/flows/criterium/values/sample-outliers.md),
  not a rule for digests. Neither batch size nor evaluation count scales
  the observation count ([CRIT-samples](../../../systura/entities/criterium/entities/CRIT-samples.md)).
- **Filter.** Correct `criterium.stats.t-digest.merging-digest/filter-outliers`
  and its use by digest stats, not the compatibility exports. It takes the
  low severe fence instead of the low mild fence. With quartiles 2 and 4,
  the fences are `[-4 -1 7 10]` (`boxplot-outlier-thresholds-test`). A mean
  of -2 is low mild, not retained. Preserve the digest classifier: retain
  both mild boundaries and count both severe boundaries as severe. When
  all fences coincide, classification flags nothing. Do not discard an
  unflagged tail. Keep the retained statistics, including `:n`, consistent
  with that selection.
- **Print.** Correct the `:print` outlier report in `viewer/print/core.clj`.
  `%d` rejects the double `:num-samples` with `IllegalFormatConversionException`.
  Weighted totals and severity rows also need compatible formatting. Keep
  the method label and the existing silence for zero counts. A valid report
  must not interrupt later views or the final flush.

Include regression cases through `bench/analyze` and `bench/view`. Cover
compression, both tails and severities, fence ties, equal quartiles with a
nonconstant tail, and printing. The small digest cases in
`digest_samples_test.clj` and the integer fixtures in `viewer/print/core_test.clj`
do not exercise the reported failure together. Protect raw results and output
(`analyse_test.clj`, `print-outlier-count-test`).

## Limits

Use the [existing contracts](project-decisions.md). Preserve raw methods,
thresholds, quantiles, compression and collection. No new report, graph work,
changes to task 007, or changes to other analyses such as histograms,
bootstrap or outlier significance. They do not determine the weight that
digest stats remove. Other viewers can read the corrected counts without
new presentation rules.
