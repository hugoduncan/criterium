# Design

`criterium.stats.kde/kde` records the `:mean` and `:variance` of the density that it estimates. The formulas depend on the kernel, thus they belong there. `kde-stats-for-metric` reads them. The numerical integration in `criterium.analyse.metrics-samples` has no other use and is deleted.

A Gaussian KDE is the average of n normal densities with the samples as means and the bandwidth as standard deviation. Its mean is thus the sample mean, and its variance is the variance of the samples (divided by n) plus the square of the bandwidth.

## Why the code used an integral

`ceab34da` (pull request 82) added `kde-stats` to derive the statistics from the density estimate. It states the integrals and the condition that the density has a mass of 1. It gives no reason of performance, and it does not mention the formulas. The condition is false on the grid, which extends the data range by 10% on each side for the plots. Nothing checked it: the R test used the same grid. An integral is not faster, because the KDE reads each sample many times.

An integral is necessary only for a density with no simple formula, for example one with a correction at its limits.

## Alternatives

- Divide the integrals by the mass on the grid (`39fa394f`, replaced): the mean was correct within 0.1% in the examples, but the standard deviation was 9% low for two separate peaks.
- A wider grid: it changes the plots and the bands.

Consequence: `:kde-stats` gives the mean that the samples give, and a standard deviation that is a little larger. This was always true of the full density.
