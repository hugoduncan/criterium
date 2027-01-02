# Task decisions

## Examples

Each row is `:transform-log`, `:quantiles`, `:outliers`, `:kde` and `:kde-stats` at `7a188bf5`. The reference is exact: the mean of a Gaussian KDE is the sample mean, and its variance is the sample variance (divided by n) plus the square of the bandwidth. The mean error is on the time scale that the view shows. The standard deviation is on the log scale.

| Data | Mass on the grid | Mean error now | SD now | SD exact |
| --- | --- | --- | --- | --- |
| Normal, 1000 samples | 1.0000 | 0.0% | 0.0194 | 0.0194 |
| Normal, 100 samples | 0.9969 | -4.2% | 0.0465 | 0.0184 |
| Normal, 30 samples | 0.9815 | -22.6% | 0.2545 | 0.0187 |
| Two peaks, 30% apart, 200 samples | 0.8629 | -85.2% | 1.7797 | 0.1374 |
| `bench`, `(reduce + (range 100))`, 171 samples | 0.9996 | -0.4% | 0.0576 | 0.0576 |
| `bench`, `(sort v)`, 132 samples | 0.9986 | -1.3% | 0.0147 | 0.0057 |
| `bench`, `(str 1 2 3)`, 177 samples | 0.9995 | -0.5% | 0.0166 | 0.0159 |

The first four rows are synthetic. The last three are one run each of the `histogram` plan with a limit of 3 s, thus the numbers change between runs.

The same data with two corrections, from a trial outside the code:

| Data | Divide by the mass: mean, SD | Grid of 4 bandwidths past the data: mean, SD |
| --- | --- | --- |
| Normal, 100 samples | +0.01%, 0.0182 | 0.00%, 0.0184 |
| Normal, 30 samples | -0.02%, 0.0178 | 0.00%, 0.0187 |
| Two peaks, 200 samples | +0.10%, 0.1249 | 0.00%, 0.1374 |
| The three `bench` rows | 0.00%, within 0.0001 | 0.00%, within 0.0001 |
