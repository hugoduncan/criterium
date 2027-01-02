# Requirements

The [scope](scope.md) applies.

1. For each metric, the mean and variance of `:kde-stats` are those of the density on the grid, divided by its mass. The three-sigma limits follow from them. If all density values are multiplied by one positive constant, no statistic changes.
2. `:min-val`, `:max-val`, `:n`, the KDE entry, the plots, the provenance and the sample statistics do not change.
3. The documentation states that the statistics describe the density on the grid, and that the spread is smaller than that of the full density when the grid cuts the tails.

Acceptance:

- A test in `:all` compares the results with the exact mean and variance of a Gaussian KDE, which do not depend on the grid. It fails on the earlier code. It includes a case on the log scale, through the analysis pipeline and the transforms of the entry. For 30 normal samples with a 2% spread, the mean on the time scale is within 0.5% of the exact value, and the standard deviation within 10%.
- A case with the mass near 1 agrees with the exact variance within 1%.
- The R comparison uses the same definition, and passes in CI.
- The `histogram` plan runs, and its report shows the corrected mean.
