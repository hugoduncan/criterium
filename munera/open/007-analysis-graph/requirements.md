# Analysis graph requirements

A benchmark user can trace a statistic back to its measurements and check which settings affected it. The [scope](scope.md) limits this task to DOT export from retained data. The [display choices](task-decisions.md) apply to the same graph, not to separate analysis runs.

## Export a retained result

Given the analysis data map, return a directed graph in Graphviz DOT text. Document how to use the `:data` of `criterium.bench/last-bench` and how to render the text with Graphviz. Export must work without Graphviz installed. It must not run the benchmark, analysis, transforms or viewers, change the input or alter existing reports.

- Check that Graphviz accepts the exported text. Quotes, backslashes, line breaks and angle brackets in labels must not change the graph or its meaning.
- Export a result that contains viewer output and raw observations. Neither becomes label content. Show the starting entry (`:samples`, `:domain` or `:call-tree`), each entry with `:provenance` and its recorded inputs. Ignore other entries. If none remain, return a valid empty graph.

## Trace actual inputs

Use the [recorded input paths and roles](../../closed/006-analysis-provenance/task-decisions.md), not the plan. Identify each retained analysis by output ID and operation. Draw each input towards its consumer and name its role. Preserve distinct IDs, full paths and shared sources.

- For raw samples, quantiles `:q`, outliers, stats and bootstrap stats, show five nodes and seven input edges. Both statistics use the same samples and outliers. Only the outlier step reads `:q` as `:quantiles`.
- Keep `:a/q` distinct from `:b/q`. Show a trace at `[:capture :trace]` as that path. Do not add skipped steps or absent optional inputs.
- If a recorded path is no longer present, identify the missing source. If an ID was reused, indicate replacement. For example, if `:q` was replaced after outlier analysis, do not claim that the latest quantiles supplied the outliers. A step that reads and replaces its own ID must not appear to consume its own output. Do not reconstruct execution order.

## Distinguish samples, evaluations and resamples

In both views, show the representation and available sample count, batch size and evaluation count on the source. Do not repeat inherited batch metadata on each consumer.

- Show 100 samples and 64 evaluations per sample as 6,400 evaluations, not 6,400 observations. Identify a digest as a digest. Do not invent a batch size or count for missing fields.
- With seed 42 and recorded bootstrap sizes of 99 for elapsed time and 100 for thread allocation, associate each count with its metric. With 500 resamples requested and used for both, show 500 per metric. Neither case changes the source counts.

## Inspect settings

Detailed (C) is the default. Show the recorded effective options, including defaults and metric-specific settings. Differences (B) keeps the selected methods, seed and resample counts but omits other unrequested defaults. In both views, show recorded requested and effective values together wherever they differ. If a requested option has no recorded effective value, show the request and say so. Do not do this for an ID that the graph already shows as an output or input. Do not present a request alone as evidence of use.

- When the options passed to a bootstrap step omit them, C shows the default bootstrap quantiles, estimate quantiles and minimum of 30 samples. B omits these defaults. Both show the seed, whether supplied or generated.
- For a request to add `[0.99]`, show that request and the full effective quantile list in both views. For the digest example (E), show medcouple requested and Tukey used.

## Add result summaries independently

Summaries are off by default. Enabling them in either view adds brief recorded results by metric. It must not change the edges, settings or sample metadata. Leave statistical estimates and confidence intervals to existing reports.

- Verify both views with summaries on and off. With summaries on, show one elapsed time outlier and zero allocation outliers for the example, even with 500 resamples. Do not treat missing counts as zero. For a digest, show the recorded `:outlier-counts` as estimated observations, as [task 008](../../closed/008-digest-outliers/requirements.md) defines them. Do not count the flagged centroid indices in `:outliers`.
- Where retained, show histogram bin count, and bin width when all bins share one, density bandwidth and grid size, mode count, autocorrelation classification, effective sample size versus the sample count used to calculate it, and the selected distribution. State the scale of each width and bandwidth, such as per batch or logarithmic. Keep settings such as grid size visible when the selected detail level requires them, even with summaries off.
