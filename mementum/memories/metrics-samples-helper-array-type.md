❌ The `metrics-samples` test helper gives the wrong array type for all quantitative metrics except elapsed time.

The helper in `criterium.analyse-test` makes a `DoubleArray` for `:elapsed-time` and a `LongArray` for each other path. Real collection (`criterium.collect/sample-maps->map-of-samples`) selects by the metric type: `:quantitative` gives `DoubleArray`, `:event` gives `LongArray`, and `:nominal` gives `ObjectArray`. Thus real `[:thread-allocation]` and `[:memory ...]` samples are doubles.

In task 007, `:autocorrelation` and `:kde` of raw `[:thread-allocation]` samples from the helper threw `ClassCastException`. The same analyses of a real `bench` result with `:metric-ids [:elapsed-time :thread-allocation]` pass. The fault is in the helper, not in the analyses.

🔁 If an analysis fails on helper data with more than one metric, compare `(class v)` for each value of `:metric->values` with a real result before you change the analysis.

Related: `digest-fixture-hides-sampled-fn-shape.md`, a helper that hides a fault in the opposite direction.
