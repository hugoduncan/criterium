# Design

`kde-stats-for-metric` integrates the density one time more, to get its mass, and divides the two moments by it. It uses the existing trapezoidal integration for all three, thus an error of the grid affects them equally. The KDE step does not change.

If the density is zero at all grid points, the mean and variance are not a number. Such a density needs a bandwidth much smaller than the distance between grid points, which only a user can supply. The earlier code gave a mean of 0, which looks like a result.

Alternatives: a wider grid, which changes the plots and the confidence bands, and the exact formulas, which need more fields from the KDE step. The user rejected both for now. The exact formulas are the reference in the test.
