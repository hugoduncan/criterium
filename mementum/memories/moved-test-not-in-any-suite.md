❌ A Kaocha suite does not report a test file that is outside its `:test-paths`. The run passes, and the test never runs.

This occurred: `24c45d30` (#88) moved most validation tests to components and replaced `bases/criterium/validation` in `:test-paths` of `validation-tests.edn`. `kde_stats_validation_test.clj` stayed in the old directory, so CI stopped running it. Planning of task 007 found this much later. The file name and the namespace pattern were correct, and thus gave no sign.

🔁 When you add, move or rename a test file, or change `:test-paths` or `:ns-patterns`:

- Look for the namespace in the output of `--print-test-plan` for the intended suite. A passing run is not evidence.
- Compare the test files that git lists with the namespaces of all suites. Each file must be in one suite.
- If two suites share a directory, use name patterns that do not overlap, such as `-validation-test$` and `-graphviz-test$`.

Related: `check-tool-passes-without-examining.md`.
