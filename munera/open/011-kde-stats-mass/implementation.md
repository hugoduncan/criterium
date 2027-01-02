# Implementation

- Step 1: `kde-stats-exact-moments-test` failed on the earlier code: 841 for an exact mean of 1002 on the time scale, a standard deviation of 0.175 for 0.0247, and results that changed with the scale of the density. The case of 1000 samples passed before and after, because the grid has all its density. All cases pass now.
- Step 2: the R formula of the validation test divides by the mass. R is not installed here, thus the formula has not run.
- Step 3: `:all` (1161 tests, 13930 assertions), `:slow` (25 tests) and `clojure -M:validation` (78 tests, R comparisons skipped) pass. Format and `check-warnings` are clean, and lint is clean with the pinned clj-kondo 2026.04.15.
- The examples of the task with the new code, as the difference from the mean of the log samples on the time scale: 0.00% for 1000 normal samples, +0.01% for 100, -0.02% for 30, and +0.10% for two peaks. A run of the `histogram` plan on `(sort v)` shows 13.2 µs for a log-sample mean of 13.19 µs (+0.22%). The rest of the difference comes from the tails that are not on the grid.
