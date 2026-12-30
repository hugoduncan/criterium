# Implementation

- Step 1: before the change, `compressed?` accepted a digest with a buffered point and `transform` did not throw. Now `transform` throws `AssertionError`. The check uses `have`, which has no effect if the code is compiled with `*assert*` false. The full `:all` suite passed (1135 tests, 13502 assertions), so no existing caller passes an uncompressed digest there.
