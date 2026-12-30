# Implementation

- Step 1: before the change, `compressed?` accepted a digest with a buffered point and `transform` did not throw. Now `transform` throws `AssertionError`. The check uses `have`, which has no effect if the code is compiled with `*assert*` false. The full `:all` suite passed (1135 tests, 13502 assertions), so no existing caller passes an uncompressed digest there.

- Step 2: before the change, the new test failed when instrumentation was initially on, both after the body and after a throw. Now the state is restored in each case. The full `:all` suite passed with seeds 1, 2 and 3 (1136 tests, 13510 assertions each). Restored validation showed no schema fault in these orders.
