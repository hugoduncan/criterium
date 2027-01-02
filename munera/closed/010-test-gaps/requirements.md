# Requirements

The [scope](scope.md) applies.

1. `clojure -M:validation` runs the three tests of `criterium.validation.kde-stats-validation-test` in the `:validation` suite, and only there. `:graphviz` still runs only the graph test. Without R, the two R comparisons skip and the consistency test runs. With R, all three pass.
2. For each metric of the default collector configuration, the helper gives the array type that `criterium.collect/sample-maps->map-of-samples` gives. A test compares the two, so that a later change to either shows.
3. A test with its own metric definitions passes them to the helper, which selects the array type from them. A path that has no definition is an error.

Acceptance: the printed test plans, the full `:all`, `:slow` and `:validation` suites, lint, format, link lint and `check-warnings`. The R comparisons need CI, because R is not installed on the development machine.
