# Task decisions

The user approved one bug fix before task 007. Counting, filtering and
printing describe the same exclusion. Fixing only the display would leave
the retained analysis wrong. Fixing only the analysis would still leave the
print report unusable.

## User's case

With `criterium.analyse.digest-samples-test/digest-samples`, batch 1, use
`[:elapsed-time]` and `(into (vec (take 9900 (cycle (range 100 110)))) (repeat 100 10000))`.
After quantiles, Tukey outliers and stats, the user saw 100 raw outliers
but 14 flagged centroids of combined weight 105. The filtered digest had
`n = 9895`. That explains an estimate of 105 out of 10,000 (1.05%). The
comparison is with removed weight, not a fixed centroid layout or exact
agreement with raw samples.
