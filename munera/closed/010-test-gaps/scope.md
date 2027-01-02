# Test gaps

Two parts of the test code give less evidence than a developer expects. The [state notes](../../../mementum/state.md) recorded both. The user approved this task after pull request 165.

- **KDE validation.** No suite runs `kde_stats_validation_test.clj`, since `24c45d30` moved the other validation tests. While it did not run, `kde/kde` began to require a typed array. The test passes a vector and now fails.
- **Sample helper.** `criterium.analyse-test/metrics-samples` gives a `LongArray` for each metric except elapsed time. Collection gives a `DoubleArray` for each quantitative metric. Thus an analysis can fail on helper data and pass on real data, or the reverse.

## Limits

Change test code and test configuration only. If a repaired test shows a fault in production code, record the fault and do not correct it here. No new check of suite membership, and no change to the R tests of the components.
