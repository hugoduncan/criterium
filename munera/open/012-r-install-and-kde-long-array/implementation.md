# Implementation

- Step 1, local runs with `bb act` (Ubuntu 24.04 on arm64, R 4.3.3) of the steps of `tests.yml`:
  - Without the BLAS, LAPACK and Fortran libraries, the earlier step passes, and four packages are missing. The new step fails with `R packages not installed: multimode, MASS, statmod, ReIns`.
  - With no fault, the step passes. `clojure -M:validation` then passes with all R comparisons (78 tests, 1434 assertions).
  - Not tested: the macOS step, and the R version of CI (4.5.2 on Ubuntu, 4.6 on macOS).
- Step 2: the new case of `kde-test` failed on the earlier code with `ClassCastException` in `data-min-max`, and passes now. It compares the complete results with `=`, with an equal sequence of seeds and the default bandwidth.
- Faults found, not corrected: eleven other functions state that they accept a `LongArray` or any typed array, and throw `ClassCastException` for it. The [state notes](../../../mementum/state.md) name them.
- Step 3: `:all` (1161 tests, 13929 assertions), `:slow` (25 tests) and `clojure -M:validation` (78 tests, R comparisons skipped) pass. Format, link-lint, `check-warnings` and lint with clj-kondo 2026.04.15 are clean.
