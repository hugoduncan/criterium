# Reliable checks

Three existing checks do not do what they state. A developer can thus trust a wrong result or examine a false failure. Correct each check with the smallest change. The [state notes](../../../mementum/state.md) and reviews of tasks [006](../../closed/006-analysis-provenance/implementation.md) and [008](../../closed/008-digest-outliers/implementation.md) supply the evidence.

- **Digest.** `compressed?` in `merging_digest.clj` calls `empty`, not `empty?`. `transform` thus accepts an uncompressed digest and silently drops its buffered points.
- **Instrumentation.** `with-clean-instrumentation` in `instrument_test.clj` leaves Malli instrumentation off. Tests that run later get no validation.
- **Timing.** `sampled-fn-test` rejects a median of exactly 10000 ns for a 10000 ns wait. The clock step on Darwin arm64 makes that value usual.

The user approved these corrections and their order, before task 007.

## Limits

No change to compression, the transform result for a compressed digest, the Kaocha hooks, the test order or the upper timing limit. If restored validation shows a schema fault, record it separately. Do not correct it here.
