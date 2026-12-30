❌ In digest analysis, an index identifies a centroid, not an observation.

For raw samples, one entry of `:outliers` is one sample. For `:criterium/digest`, it is one centroid, whose `:weight` is the number of observations. Code that has the raw model gives plausible but wrong results. Task 008 found 14 flagged centroids that represent 105 of 10,000 observations. The report said 14.

🔁 Rules for code that uses a digest:

- Count: add centroid weights. Read `:outlier-counts`; do not count the keys of `:outliers`.
- Filter: keep the complement of the flagged indices. Do not compare means with the `:thresholds` again. Time thresholds are wrong for log values, and coincident thresholds flag nothing but remove the tail.
- Reuse: indices stay valid after `compress` with an empty buffer and after a monotonic increasing `transform`. They are not valid for a digest that got new points.
- Print: weights are doubles, and `%d` rejects a double. Convert with `long` at the print call.

✅ Test with a flagged centroid of weight more than 1. If all flagged weights are 1, an index count passes. Check that the sum of `:outlier-counts` equals the original weight minus the `:n` of the filtered stats.
