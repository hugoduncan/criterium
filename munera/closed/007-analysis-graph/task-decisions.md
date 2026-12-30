# Task decisions

Use the [display choices](requirements-questions.md) as follows:

- Detailed (C, default): show the effective settings, including defaults such as bootstrap quantiles and minimum sample count.
- Differences (B, optional): keep the method, seed and per-metric resample counts, but omit the extra defaults.
- In both views, show requested and effective values together when they differ. For example, a digest can use Tukey when the user requested medcouple (E).
- Result summaries are a separate option. For example, show outlier counts by metric to explain why the default resample counts differ. Hiding summaries must not hide sample metadata or settings.

Put the sample count and batch size on the source, not on each consumer. A batch of 64 evaluations gives one observation per metric. A bootstrap resample count is a separate setting. In `criterium.util.bootstrap/bootstrap-results` it defaults to the filtered sample count for each metric, but the user can override it.
