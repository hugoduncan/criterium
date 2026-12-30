❌ An assertion on `:metric->values` can pass without examining any observation.

The values are `criterium.array` types (`DoubleArray`, `LongArray`, `ObjectArray`), not vectors:

- `pr-str` prints the class and an address, but no elements.
- `=` compares identity. Two arrays with the same content are not equal, and a changed array is equal to itself.

In task 007, two tests passed for this reason until the implementation review (`a8155768`):

- "The output contains no observation" searched for a number that the array never prints. The other candidates hid it also: a double prints as `9.87654321E8`, and `:log-samples` holds logarithms.
- "The input is unchanged" compared two maps that share the same arrays.

🔁 For a test of analysis data:

- To compare content, convert it first: `(arr/fold a conj [])`. For an unchanged input, do this before and after the call.
- To show that a value does not leak, put a plain, printable value at the field that the code must not read. Then make the code read it, and check that the test fails.

See `no-observations-test` and `pipeline-test` in `criterium.analysis-graph-test`.
