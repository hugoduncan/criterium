# Implementation

- Step 1, local runs with `bb act` (Ubuntu 24.04 on arm64, R 4.3.3) of the steps of `tests.yml`:
  - Without the BLAS, LAPACK and Fortran libraries, the earlier step passes, and four packages are missing. The new step fails with `R packages not installed: multimode, MASS, statmod, ReIns`.
  - With no fault, the step passes. `clojure -M:validation` then passes with all R comparisons (78 tests, 1434 assertions).
  - Not tested: the macOS step, and the R version of CI (4.5.2 on Ubuntu, 4.6 on macOS).
