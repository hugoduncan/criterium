- EVIDENCE_OBLIGATION (due: implementation): Record the Kaocha run that takes unbatched sampled-function data through `bench/analyze` and `bench/view` with both stats helpers instrumented. Include negative controls for invalid raw batch sizes. A batched fixture alone cannot show that this path works. Source: project-decisions.md, Validation at the source; requirements.md, sections 3 and 4.
- No architectural review feedback.
- Instrumentation: `sampled_fn.clj` sets `:source-id` to nil. The full `digest-samples-map` schema requires a keyword. Check batch size at `metric->digest` without imposing that schema.
- No ambiguity review feedback.
- No inconsistency review feedback.
- Centroid indices: the `compress` call in [digest stats](../../../bases/criterium/src/criterium/analyse/digest_samples.clj) preserves indices because [`merge-new-values`](../../../components/stats/src/criterium/stats/t_digest/merging_digest.clj) returns the same digest when `:temp-centroids` is empty.
- EVIDENCE_OBLIGATION PLANNED: Record the Kaocha run that takes unbatched sampled-function data through `bench/analyze` and `bench/view` with both stats helpers instrumented. Include negative controls for invalid raw batch sizes. A batched fixture alone cannot show that this path works. Step: steps.md item 4b.
- Step 2b: `:compilation` in `digest_samples_test.clj` is an event metric. For a nested quantitative path, `digest-samples` selects the whole `:memory` group. Supply all three `:used` paths or narrow the fixture definitions.
- Plan ambiguity review: no new actionable feedback.
- Plan inconsistency review: no new actionable feedback.
- Step 3b: [analyse/stats](../../../bases/criterium/src/criterium/analyse.clj) keeps `:outliers-id` even when the entry is absent. Check `[:provenance :inputs :outliers]` for the actual input ([assoc-result](../../../bases/criterium/src/criterium/analyse/provenance.clj)).
- Step 1a: `valid-collected-metrics-map` is not a samples entry. Use the metrics samples fixture with the collected samples type. Both schema namespaces passed (44 tests, 252 assertions).
- Step 1b: `criterium.schema.instrument-test/selected-batch-test` passed (15 assertions). Its 32 calls give elapsed-time `:n` 32 without filtering. For 4b compare calls with `:num-samples`, not filtered `:n`.
- Step 2a: `compressed-outlier-counts-test` reproduced 14 instead of 105 before the fix. All flags are `:high-severe`. The digest analysis namespace passed (5 tests, 61 assertions).
- Step 2b: Missing inputs trigger `AssertionError` from `have`. For 3b, expect 20 elapsed and 21 heap observations retained. Digest analysis passed (6 tests, 73 assertions).
- Step 3a: The direct filter test supplies indices without thresholds to detect reclassification. It and the digest analysis tests passed (7 tests, 78 assertions).
- Step 3b: Digest analysis passed (8 tests, 155 assertions). The compressed fixture also exercises both stats sources with a single custom outliers ID.
- Step 4a: The test viewer prints a footer on flush. Two reports followed by one footer check ordering. Focused print and raw analysis run: 23 tests, 297 assertions passed.

## Step 4b

`clojure -M:kaocha:dev:test :all --reporter dots --focus criterium.schema.instrument-test/selected-batch-test`

Fresh Kaocha process: 1 test, 17 assertions, 0 failures. Both `->stats-map`
and `stats` passed `instrumented?`. For 32 sampled calls without batch or
count metadata, `bench/analyze` gave elapsed `:n` and outlier `:num-samples`
both 32. `bench/view` with `:print` and `:outlier-counts` returned the same
map. Raw stats accepted batch 2 and raised `:malli.core/invalid-input` for
absent, nil, 0, -1 and 1.5. Digest log transformation accepted 2 and rejected
0, -1 and 1.5 by the same validation check.

- EVIDENCE_OBLIGATION MET: Unbatched analysis and printing with raw batch controls. See [step 4b](#step-4b).

## Implementation review

- Reviewed revision: `d0bcb477`, worktree clean, no uncommitted inputs.
  Perspectives: implementation, tests, test shape, documentation, code shape.
  All five reported complete coverage of the task's obligations and changed
  files. Not covered: CI results, rendered notebooks. The
  authorised corrections (A1 to A12) are in steps.md, section 5.
- Rejected: a manual changelog entry. `release.yml` regenerates `CHANGELOG.md`.
  For a release note, the squash merge needs a `fix:` subject.
- A1 to A6: `check-warnings` found no warnings. The full Kaocha `:all` suite
  passed (1131 tests, 13461 assertions). In-memory changes to the code showed
  that the report test fails for index counts, printed zero rows and changed
  class names, and that each `check-retained-stats` failure names its case.
  The two tests that use `with-preserved-instrumentation` passed and restored
  the state from both initial states.
- A7 to A12: `code-lint`, `code-format check`, `link-lint` and `check-warnings`
  pass. The full `:all` suite passed again (1131 tests, 13461 assertions).
  No correction is held. The corrections after `d0bcb477` have no review.
