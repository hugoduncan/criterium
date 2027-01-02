# Requirements

The [scope](scope.md) applies.

1. For each metric, the mean and variance of `:kde-stats` are the exact ones of the full Gaussian KDE: the mean of the samples, and their variance (divided by n) plus the square of the bandwidth. The three-sigma limits follow from them. The samples are those of the KDE, after the removal of outliers.
2. `:min-val`, `:max-val`, `:n`, the grid, the density, the bands, the plots, the provenance and the sample statistics do not change. The KDE result has two more fields.
3. The documentation states what the statistics describe, and that the mean is the sample mean.

Acceptance:

- A test in `:all` compares the recorded moments with a numerical integration of the density over a grid that is wide enough, thus it does not use the formulas. It includes a case that the KDE grid cuts.
- A test of the analysis pipeline on log samples checks the mean on the time scale and the standard deviation.
- R integrates the density of R itself (`dnorm`), not the grid of Criterium, and agrees. This needs CI.
- The `histogram` plan runs, and its report shows the corrected mean.
