# Statistics of the density estimate

A user of the `histogram` plan sees a mean and a three-sigma range from `:kde-stats`. They can be wrong, with no notice. `kde-stats` integrates the density over the KDE grid and assumes that the density has a mass of 1 there. The grid extends the data range by 10% on each side, thus it cuts the density when the bandwidth is large in comparison.

The plan calculates the KDE of `:log-samples`. A missing mass thus scales the logarithm of the time, and a small loss gives a large error in the time that the view shows. See the [examples](task-decisions.md).

Outcome: for a density that the grid cuts, the mean and variance are those of the density, within a stated tolerance. This applies to raw and log samples.

Rely on [CRIT-transforms](../../../systura/entities/criterium/entities/CRIT-transforms.md) to show values, and on the [provenance](../../closed/006-analysis-provenance/task-decisions.md) of the entry. The function `kde-stats-for-metric` in `criterium.analyse.metrics-samples` makes the calculation.

## Limits

No change to the bandwidth, the modes, the confidence bands or the sample statistics. `:min-val` and `:max-val` stay the limits of the grid. The choice of the correction decides if the grid and the plots change: see the [question](requirements-questions.md).

The R comparison uses the grid of Criterium on both sides, thus it cannot show this fault. The task needs a check that does not depend on the grid.
