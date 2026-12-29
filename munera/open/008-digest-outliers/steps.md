# Digest outliers: implementation checklist

Use the checks in the corresponding [plan](plan.md) slice. Run focused
Kaocha tests with the project hooks after each change.

## 1. Validate the selected source

- [x] 1a. Apply the batch checks at the raw and digest accessors and both
  stats helpers in development instrumentation. Check the full matrix in plan
  §1.
- [x] 1b. Exercise both sources through `bench/analyze` with custom IDs. Check
  validation before transformation and read stats from real unbatched calls
  without adding metadata.

## 2. Count observations

- [ ] 2a. Reproduce the compressed case through `bench/analyze`. Sum
  classified weights in `digest-outliers` and compare all four integer counts
  with the original centroids.
- [ ] 2b. Check independent paths, selection, unscaled `W`, source links,
  requested and effective options, and missing-input failures as in plan §2.

## 3. Filter by index

- [ ] 3a. Replace fence filtering in the stats component. Verify the retained
  records, digest fields, boundary ties and no-flag identity in plan §3.
- [ ] 3b. Reconcile counts with `W - :n` and all statistics for the
  compressed, two-path, fence and equal-quartile cases. Check missing inputs
  to optional filtering and reuse of `:bad` for log stats, including
  provenance.

## 4. Report and verify

- [ ] 4a. Correct local integer formatting. Check the real `bench/view`
  output, percentages, silence, later view, flush and return cases in plan §4.
  Run the raw analysis and print regressions.
- [ ] 4b. Produce the [Kaocha evidence obligation](implementation.md) for
  unbatched sampled functions and invalid raw batch sizes (requirements
  §§3–4). Run the 1b case and controls together in a fresh process:
  `clojure -M:kaocha:dev:test :all --reporter dots --focus <namespace/test>`.
  Use the actual test names. With hooks active, verify that `->stats-map`
  and `stats` are instrumented.
  - Pass real `sampler/samples-map` data with neither `:batch-size` nor
    `:num-samples` through `bench/analyze`. Read the derived stats and pass
    the result to `bench/view` with `:print` and `:outlier-counts`. Check
    `W` against calls.
  - Confirm raw analysis accepts a positive integer batch and rejects
    missing, nil, zero, negative and non-integer batches by validation
    exception.
  - Record the command, test names, instrumentation checks, call count,
    view outcome, control results and run summary in `implementation.md`.
    Append the matching MET entry with the evidence location when checking
    this item.
