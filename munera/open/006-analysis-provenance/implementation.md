# Implementation evidence

- Statistics: the raw and digest suites and first two provenance tests passed (27 tests, 344 assertions). After adding the correlation and tail case the three provenance tests passed (17 assertions). Digest outliers use Tukey, not the requested medcouple method.

- Replay: 16 tests, 107 assertions passed in the provenance, bootstrap and metrics-samples suites. A generated seed reproduced bootstrap estimates after filtering. A reused seeded plan reproduced the KDE, modes and fitted parameter intervals. Resolved the documented bootstrap option defaults at the analysis boundary so the zero-argument step works.

- Trace and domain results: 53 tests with 555 assertions passed across the allocation, call graph, domain and provenance suites. Checked custom trace paths, skipped analyses and a domain made from the output of stats.

- Review: resolved both quantile lists and the per-fit replicate size. Replaced an invalid test fixture with data from the outlier step after Malli rejected it. The instrumented provenance suite passed (8 tests, 54 assertions). Domain source selection remains to check.

- Review: domain extraction and comparison now include paths relative to each run, in domain order. Checked bootstrap, stats and one-shot sources in one domain. The domain and provenance suites passed (39 tests, 443 assertions).

- Final verification: the README.ALPHA example repeated a live bootstrap result exactly. Kaocha :all passed (1123 tests, 13301 assertions). Code lint, formatting, link lint and check-warnings (287 namespaces) passed. Did not run slow or native-agent suites.

## Implementation review

- Reviewed revision: `f0b6fd66`, worktree clean, no uncommitted inputs. Perspectives: implementation, tests, test shape, documentation, code shape. All five reported complete coverage of the obligations and changed files. Not covered: native-agent, blackhole and R validation, and the cause of the `:slow` failure at `sampled_fn_test.clj:24`. The corrections after `f0b6fd66` have no review.
- Rejected parts: omit digest `:quantiles` (used for the bin width with one centroid); a shared domain source selector; shared constants for the quantile lists, the digest Tukey rule and each default literal.
- A1 to A13: Kaocha `:all` passed (1135 tests, 13499 assertions), as did lint, format, link lint and `check-warnings`. In-memory changes to the code, one for each fault class that the assessment names, all caused failures in the provenance or bootstrap suites. Outlier, stats, histogram, tail, seeded bootstrap, regression, log-log and comparison values equalled those of the `f0b6fd66` source on raw and digest fixtures.
- Obstacle: the assessment does not mention TS-10. It is held in steps.md.
- M1 to M4: Kaocha `:all` passed again (1135 tests, 13499 assertions), as did lint, format, link lint and `check-warnings`. No caller of the deleted function exists. The value comparison with `f0b6fd66` is still equal. Only TS-10 is held.

- TS-10, after the review: each of the nine loops has a `testing` context with the entry ID. With a wrong expected value in each loop of a temporary copy, all 23 failures named their entry. The provenance suite has 94 assertions before and after. The full `:all` suite passed (1135 tests, 13499 assertions). Lint, format and `check-warnings` found no errors or warnings. No finding is held.
