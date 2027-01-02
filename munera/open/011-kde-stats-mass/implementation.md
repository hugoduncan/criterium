# Implementation

- Step 1: `kde-stats-exact-moments-test` failed on the earlier code: 841 for an exact mean of 1002 on the time scale, a standard deviation of 0.175 for 0.0247, and results that changed with the scale of the density. The case of 1000 samples passed before and after, because the grid has all its density. All cases pass now.
- Step 2: the R formula of the validation test divides by the mass. R is not installed here, thus the formula has not run.
- Step 3: `:all` (1161 tests, 13930 assertions), `:slow` (25 tests) and `clojure -M:validation` (78 tests, R comparisons skipped) pass. Format and `check-warnings` are clean, and lint is clean with the pinned clj-kondo 2026.04.15.
- The examples of the task with the new code, as the difference from the mean of the log samples on the time scale: 0.00% for 1000 normal samples, +0.01% for 100, -0.02% for 30, and +0.10% for two peaks. A run of the `histogram` plan on `(sort v)` shows 13.2 µs for a log-sample mean of 13.19 µs (+0.22%). The rest of the difference comes from the tails that are not on the grid.

## Exact formulas

The notes above describe the division by the mass, which this change replaces.

- Steps 4 and 5: `kde/kde` records `:mean` and `:variance`. `kde-test` compares them with an integral of the density over a grid of 10 bandwidths past the data, for one and two modes, within 1e-9. The integration in `metrics_samples.clj` is deleted.
- Step 6: R integrates the sum of `dnorm` with `integrate`, and uses only the samples and the bandwidth of Criterium. It has not run, because R is not installed here.
- Step 7: `:all` (1161 tests, 13928 assertions), `:slow` (25 tests), `clojure -M:validation` (78 tests, R comparisons skipped) pass. Format, lint with the pinned clj-kondo 2026.04.15 and `check-warnings` are clean. In the examples of the task, the mean on the time scale is equal to that of the samples. The standard deviation is 0.0184 for 100 normal samples, 0.0187 for 30 and 0.1374 for two peaks, which are the exact values. The `histogram` plan on `(sort v)` shows 11.6 µs for a log-sample mean of 11.62 µs.
- Fault found, not corrected: `kde/kde` states that it accepts a `LongArray`, but `data-min-max` throws `ClassCastException` for it. Collection gives a `DoubleArray` for each quantitative metric, thus real results are not affected.
