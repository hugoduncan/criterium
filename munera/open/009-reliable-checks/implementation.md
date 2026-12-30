# Implementation

- Step 1: before the change, `compressed?` accepted a digest with a buffered point and `transform` did not throw. Now `transform` throws `AssertionError`. The check uses `have`, which has no effect if the code is compiled with `*assert*` false. The full `:all` suite passed (1135 tests, 13502 assertions), so no existing caller passes an uncompressed digest there.

- Step 2: before the change, the new test failed when instrumentation was initially on, both after the body and after a throw. Now the state is restored in each case. The full `:all` suite passed with seeds 1, 2 and 3 (1136 tests, 13510 assertions each). Restored validation showed no schema fault in these orders.

- Step 3: `sampled-fn-test` passed in 10 of 10 runs on Darwin arm64. Before the change it failed in 4 of 5 runs at `d893f342` and 3 of 5 at `19c16930`.
- Step 4: the full `:all` suite (1136 tests, 13510 assertions) and the full `:slow` suite (25 tests, 159 assertions) passed. Lint, format, link lint and `check-warnings` found no errors or warnings. The native-agent and R validation suites were not run.
