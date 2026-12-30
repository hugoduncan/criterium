# Display choices

- [x] SCOPE_QUESTION: Should the graph include small summaries of analysis results, such as the number of outliers by metric, in addition to flow, options and sample metadata? In the example, one elapsed time outlier and zero allocation outliers explain the default 99 and 100 resamples. With 500 resamples requested, the outliers stay the same. The counts come from the outlier result, not its provenance.
  Answer: “2 ok, but optional.”

- [x] REQUIREMENTS_QUESTION: Which labels should appear by default? A: compact (added p99, method and resample counts). B: also show requested and effective values when they differ, and the seed. C: also show the other defaults, such as bootstrap quantiles and minimum sample count. For digest input the requested medcouple method becomes Tukey; the effective method matters even in A.
  Answer: “1 C, but B is optioanl.” “3 agree on E”
