# Requirements

The [scope](scope.md) applies.

1. Each step of `tests.yml` that installs R packages, on Ubuntu and macOS, fails if a package that it requests is missing after the installation. The message names each missing package. A failure to install Rserve stops the step before the other packages.
2. `kde/kde` accepts a `LongArray`. The result is equal to the result for the `DoubleArray` with the same values, for the same random numbers.
3. The packages, their repositories and the results for a `DoubleArray` do not change.

Acceptance:

- With a fault that stops the build of a package, the earlier step passes and the new step fails with the name of the package.
- With no fault, the step passes in CI on Ubuntu and macOS.
- A test in `:all` compares the two complete KDE results. It fails on the earlier code.
- `:all`, `:slow`, `clojure -M:validation`, `check-warnings`, format, link-lint and lint with clj-kondo 2026.04.15 pass.
