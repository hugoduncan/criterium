# Analysis graph: implementation checklist

Use the checks of the corresponding [plan](plan.md) slice. After each step,
run the focused tests:
`clojure -M:kaocha:dev:test --reporter dots --focus criterium.analysis-graph-test --focus criterium.analysis-graph.settings-test --focus criterium.analysis-graph.values-test --focus criterium.analysis-graph.summaries-test`.
From step 6b, also run `clojure -M:validation :graphviz --reporter dots`, which
needs `dot` on the path. Commit after each step.

## 1. Nodes and input edges

- [x] 1a. Create `criterium.analysis-graph` with `graph`: argument checks,
  shown entries, and a first label line and operation line for each node.
  Pass `arguments-test` and `shown-entry-test`.
- [x] 1b. Add input edges with rules 2, 3 and 5 and the sort order. Pass
  `pipeline-test` (five nodes, seven edges), `identity-test` and
  `missing-source-test`. Assert that the input data map is unchanged.

## 2. Versions

- [x] 2a. Follow `:previous` in a loop. Add earlier versions, replaced IDs,
  rule 1, the unrecorded earlier value and the "replaced by" edges.
- [x] 2b. Add rule 4, the "version not recorded" node and the "possible
  version" edges. Check the rule order with the removed path under a
  replaced ID.
- [x] 2c. Add the "not readable" lines for `:inputs`, a path and
  `:previous`. Pass `versions-test` and `unreadable-record-test`.

## 3. Values and sample metadata

- [x] 3a. Add the complete and bounded print functions with the plan
  bounds and the fixed print settings. Change the sort of step 1b to use
  them, so that the print settings of the caller do not change the order.
  Pass `values-test`, which checks the functions, IDs and edge paths.
- [x] 3b. Add the type line and the sample metadata lines, with the product
  of evaluations and the number format. Pass `sample-metadata-test` and
  `no-observations-test`.
- [x] 3c. Add the rule for an entry with provenance and the allocation
  trace line. Pass `derived-samples-test` and `allocation-trace-test`.

## 4. Settings

- [x] 4a. Print the record and result of each analysis that slices 4 and 5
  read, and note the key names in `implementation.md` if they differ from
  the plan.
- [x] 4b. Add the detailed settings lines, with `:by-metric` lines by
  metric, and the "not readable" line for a wrong shape. Pass the detailed
  view of `settings-values-test`: complete quantile lists and metric paths.
- [x] 4c. Add the requested and effective comparison with its equality
  rules and the ID rule. Pass `requested-effective-test` and
  `equality-test`.
- [x] 4d. Add the differences view. Pass `differences-key-test`, and
  `settings-values-test` and `bootstrap-settings-test` in both views.

## 5. Summaries

- [x] 5a. Add the walk from a record to the origin of its `:samples`
  source, with the visited set. Add the outlier lines and their unit. Pass
  `outlier-summary-test`.
- [x] 5b. Add the lines for histogram, KDE, modes, autocorrelation
  classification, effective sample size and distribution fit, with the
  scale text, and the "not readable" line for a summary field with the
  wrong shape. Pass `result-summary-test` and `scale-test`.
- [x] 5c. Pass `independence-test` for both detail levels, and the check
  that the KDE grid size is in the detailed settings with summaries off.

## 6. DOT text and the Graphviz check

- [x] 6a. Add `dot` with generated names, quoted labels and the three
  escape rules. Pass `dot-text-test`, including the empty graph and the
  check that no label line is empty.
- [x] 6b. Add the `:graphviz` suite to `validation-tests.edn` and
  `graphviz-test` to `criterium.validation.analysis-graph-graphviz-test`:
  render SVG with `dot`, parse it without the external DTD and compare nodes,
  edges and label lines with the model, with the line break rule applied.
  Confirm that `:all` and `:validation` do not select the test. Verify the failure message one time with `dot` removed from `PATH`, and
  record the result in `implementation.md`.

## 7. Documentation, tools and final checks

- [x] 7a. Document `dot` in `README.ALPHA.md`. Run the example in a REPL
  and render its output with Graphviz.
- [x] 7b. Install Graphviz in the `tests` job of `tests.yml` (Ubuntu and
  macOS), before "Validation tests". Describe the `:graphviz` suite in
  `.claude/CLAUDE.md` ("Testing" command block and "Validation Tests") and in
  `bases/criterium/validation/README.md`. Correct the text there that says
  that `clojure -M:validation` needs only R or that all its tests skip, as
  plan slice 7 states. Do not change `release.yml`. Review the workflow diff;
  record in `implementation.md` that the workflow did not run.
- [ ] 7c. Run the final checks of plan slice 7 on the final code, including
  the `:graphviz` suite, and `:all` with `dot` not on the path. Confirm
  that the diff of the task has no file of the views or viewers. Record
  the commands and results in `implementation.md`.
