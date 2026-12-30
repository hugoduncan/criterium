# Requirements

The [scope](scope.md) applies.

1. `compressed?` is true only for a digest with no buffered points. `transform` throws for a digest with buffered points. Its results for compressed and empty digests do not change.
2. After `with-clean-instrumentation`, instrumentation has the state that it had before, also if the body throws. The body still starts with instrumentation off.
3. `sampled-fn-test` accepts a median from 10000 ns, inclusive, to 11000 ns, exclusive.

Acceptance: a regression test for 1 and 2 that fails on the earlier code, repeated runs for 3, and a pass of the full `:all` suite, lint, format, link lint and `check-warnings`.
