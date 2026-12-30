# Design

- Add `bases/criterium/validation` to the `:test-paths` of the `:validation` suite. The name patterns of the two suites do not overlap. Give the KDE a `DoubleArray`, as `criterium.stats.kde-validation-test` does. Do not move the file: it tests `criterium.analyse.metrics-samples`, which is in the base.
- Select the array type from the `:type` in the metric definitions, as collection does. Add an arity to the helper that takes the definitions. Three bootstrap tests replace the definitions after the call; they pass them instead. Do not call the collection function from the helper: the comparison in the test would then prove nothing.
