# Design

## R packages

`scripts/install-r-packages.R` installs the packages that its arguments name, and then loads the namespace of each one. It stops with the names of those that do not load. The four calls in `tests.yml` use it. R prints the reason for each failed load.

Alternative: `options(warn = 2)` makes each warning an error. This is shorter, but it also fails for harmless warnings. For example, R 4.3 warns that the newest `MASS` needs a newer R, and the `MASS` of the system is sufficient.

Consequence: if a new version does not build, but an older one is installed, the step passes. The package is not missing.

## KDE

`kde` converts the samples to a `DoubleArray` one time, after the check for empty data, and uses only the converted samples. The results are thus equal by construction. The conversion does not copy a `DoubleArray`.

Alternative: correct `data-min-max`. This is not sufficient, because `criterium.stats.core/mean` also throws for a `LongArray`. It would also change other public functions, which the scope excludes.
