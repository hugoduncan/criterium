# Choice of the correction

- [x] SCOPE_QUESTION: Which density must `kde-stats` describe? A: the part on the grid, divided by its mass. One change in `kde-stats-for-metric`, and no plot changes. In the two-peak example the standard deviation stays 9% low, because the tails are not on the grid. B: the full density, with a grid of 4 bandwidths past the data. The results agree with the exact values, but the KDE plots, the confidence bands and their cost change for all users. C: the full density, from the exact formulas. The KDE step must then record the sample mean and variance. The plots do not change, but the mean is always the sample mean, thus `:kde-stats` adds only the wider spread.
  Answer: “accept A”
