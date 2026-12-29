# Implementation evidence

- Statistics: the raw and digest suites and first two provenance tests passed (27 tests, 344 assertions). After adding the correlation and tail case the three provenance tests passed (17 assertions). Digest outliers use Tukey, not the requested medcouple method.

- Replay: 16 tests, 107 assertions passed in the provenance, bootstrap and metrics-samples suites. A generated seed reproduced bootstrap estimates after filtering. A reused seeded plan reproduced the KDE, modes and fitted parameter intervals. Resolved the documented bootstrap option defaults at the analysis boundary so the zero-argument step works.

- Trace and domain results: 53 tests with 555 assertions passed across the allocation, call graph, domain and provenance suites. Checked custom trace paths, skipped analyses and a domain made from the output of stats.

- Review: resolved both quantile lists and the per-fit replicate size. Replaced an invalid test fixture with data from the outlier step after Malli rejected it. The instrumented provenance suite passed (8 tests, 54 assertions). Domain source selection remains to check.

- Review: domain extraction and comparison now include paths relative to each run, in domain order. Checked bootstrap, stats and one-shot sources in one domain. The domain and provenance suites passed (39 tests, 443 assertions).

- Final verification: the README.ALPHA example repeated a live bootstrap result exactly. Kaocha :all passed (1123 tests, 13301 assertions). Code lint, formatting, link lint and check-warnings (287 namespaces) passed. Did not run slow or native-agent suites.
