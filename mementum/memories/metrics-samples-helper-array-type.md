❌ A test helper that guesses an array type can make an analysis fail on test data and pass on real data.

Collection (`criterium.collect/sample-maps->map-of-samples`) selects the array by the metric type: `:quantitative` gives `DoubleArray`, `:event` gives `LongArray`, and `:nominal` gives `ObjectArray`. The helper `criterium.analyse-test/metrics-samples` gave a `LongArray` for each path except elapsed time. In task 007, `:autocorrelation` and `:kde` of `[:thread-allocation]` helper data thus threw `ClassCastException`.

✅ Task 010 corrected the helper. It reads the type from the metric definitions, and `metrics-samples-test` compares it with collection for each default metric.

🔁 For sample data in tests:

- Use `metrics-samples`. For a metric that is not in the default configuration, pass its definitions as the third argument. Do not `assoc` `:metrics-defs` after the call.
- A path without a definition throws "No matching clause". Add the definition; do not add a default type.
- If an analysis fails on test data only, compare `(class v)` for each value of `:metric->values` with a real result before you change the analysis.

Related: `digest-fixture-hides-sampled-fn-shape.md`.
