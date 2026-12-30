# Analysis graph: implementation log

## Slice 1: nodes and input edges

- `:from` and `:to` of an edge are `[kind identity]` vectors. Node kinds are `:entry`, `:path-source` and `:missing-source`. The edge kind is `:input`.
- Until slice 2, a replaced ID shows its current entry as the source, and an entry that reads its own ID has an edge to itself. Do not document or release the export before slice 2.
- A path that is not sequential is not handled until step 2c.
- Verification: `:all` (1141 tests), `bb code-lint`, `bb code-format check` on the two new files, `bb link-lint` and `check-warnings` pass.

## Slice 2: versions

- More node kinds: `:earlier-version` with the identity `[id position]`, `:unrecorded-value` and `:version-not-recorded` with the ID. Position 1 is the version immediately before the current one. More edge kinds: `:replaced-by` and `:possible-version`.
- The limit in the slice 1 notes on reused IDs no longer applies.
- Two wrong shapes that the design does not name: an empty path, and a `:provenance` that is not a map. Each gives a "not readable" line.
- Slice 3 can use the `version` maps (`:id`, `:record`, `:node`, `:previous-node`) to follow a `:samples` source.

## Slice 3: values and sample metadata

- Steps 3b and 3c are in one commit, because the counts of a derived entry depend on both.
- `print-complete` and `print-bounded` give the text of a value. `sort-by-text` sorts by the complete text. The operation, a role and the type are bounded; a role is complete in the sort order.
- `context` holds `:data`, `:entries`, `:replaced`, `:versions` (by node) and `:trace-paths`. `samples-source` gives the node of the `:samples` input. Slice 5 can use it for the walk to the origin.
- `:log-samples` retains `:num-samples` and `:batch-size`, but no `:eval-count`. It thus shows the product when no source shows the counts.
- The product line replaces the separate sample count and batch size lines.
- An allocation trace without an evaluation count gives a line with the path only.
- The project standard limits a file to 800 lines. Check the length of both new files when slices 4 and 5 add to them.

## Slice 4: settings

- Steps 4a to 4d are in one commit, because one function makes the lines of both views.
- The print functions moved to `criterium.analysis-graph.values`, and the settings are in `criterium.analysis-graph.settings`, because one file would exceed 800 lines. Slice 5 can put the summaries in `criterium.analysis-graph.summaries` in the same way.
- Option names in the real records: `bootstrap-stats` uses `:bootstrap-size`, not `:n-bootstrap`; `outliers` uses `:outlier-method`. A request with the other name is thus "not recorded".
- `overridden?` decides if a request differs. A record that has unreadable `:options` shows each request as "not recorded", after the "not readable" line.
- Result fields for slice 5, read from the retained results:
  - `:outliers` is nested by metric keyword: `[:outliers :elapsed-time :outlier-counts]`. The digest result also has integer counts there.
  - `:histograms`, `:kdes`, `:modes` and `:fits` have the metric path as the key. A raw histogram has `:width`, a digest histogram has `:widths`. A KDE has `:bandwidth` and `:grid`. Modes have `:n-modes`.
  - A `:fits` entry can have no `:best-model`: thread allocation gave none.
  - A digest `:log-samples` retains no count and no batch size.
- For slice 5 test data: `autocorrelation` and `kde` of raw `:samples` fail on `[:thread-allocation]` samples, because the helper makes long arrays. Use `[:elapsed-time]` only. No `autocorrelation` result was read; read the ESS and classification results in slice 5.
- Verification: `:all` (1154 tests), `check-warnings`, `bb code-lint` and `bb code-format check` pass.
- `arguments-test` now includes a bootstrap step with requested options, so that it covers the settings lines. Add a slice 5 analysis in the same way. A second commit of this slice corrects the format of that test.

## Slice 5: summaries

- Steps 5a to 5c are in one commit, because one table selects the lines of all result types. They are in `criterium.analysis-graph.summaries`. Each line starts with "result for metric", so that it is not confused with a settings line.
- `samples-sources` in `criterium.analysis-graph` does the walk. It follows only `:transform-log` records and stops at a repeated source. The last source gives the scale.
- The outlier unit uses the type of the first source in the walk that retains a value. A custom step that writes a digest thus gives "estimated observations", also if it read metric samples.
- A batch size that is not a number gives "scale not determined", because the source already says that the field is not readable.
- `readable-map` and `quantity` moved to `criterium.analysis-graph.values`, because more than one namespace uses them.
- Real results: classification is in `:classification-data`, effective sample size in `:effective-sample-size-data`. `kde` and `modes` read `:log-samples` by default. `modes` gave 0 modes for 100 unimodal samples, thus the test data has two modes. The cause of the 0 was not examined; it is outside this task.
- Verification: the focused tests (22 tests), `bb code-lint`, `bb code-format check` and `check-warnings` pass.

## Slice 6: DOT text and the Graphviz check

- The text is written in `criterium.analysis-graph.dot-text`. Line styles: dashed for an earlier version and its "replaced by" edge, dotted for a source that is not known or missing and for a "possible version" edge.
- `clojure -M:validation :graphviz --reporter dots` with Graphviz 16.1.2: 1 test, 14 assertions, no failures, no R.
- With `dot` removed from `PATH`: exit status 6, 6 errors. Each has the message "Cannot run the Graphviz program `dot`. Install Graphviz and put `dot` on the path."
- With the escape of `&` removed from the code, the test failed, as it must. The code was restored.
- Suite selection: the test plan of `:all` does not contain the Graphviz test. `clojure -M:validation :validation` marks the `:graphviz` suite as skipped and passes (74 tests).

## Slice 7: documentation, tools and final checks

- The README example ran on a real `bench` result: 10 nodes. `dot -Tsvg` rendered the default graph, and the differences view with summaries, with exit status 0.
- The change to `tests.yml` was reviewed and is valid YAML. The workflow did not run, because a push needs the authority of the user. `release.yml` is unchanged.
- To check in CI: `graphviz-test` requires empty standard error from `dot`. Only Graphviz 16.1.2 on macOS was used, and the runners can have another version or font setup.
- Final checks on the code of `175bfce5`:

  | Command | Result |
  | --- | --- |
  | `clojure -M:kaocha:dev:test :all --reporter dots` | 1159 tests, 0 failures, with `dot` and with `dot` not on the path |
  | `clojure -M:validation --reporter dots` (both suites) | 75 tests, 0 failures. It was not checked if R was available or if the R tests skipped. |
  | `bb code-lint`, `bb code-format check`, `bb link-lint` | no errors |
  | `clojure -M:dev:test:check-warnings` | no warnings |

- The diff of the task contains no file of the views or viewers.

## Implementation review and its corrections

- Reviewed revision: `a6ce6dc3`, with a clean worktree and no uncommitted inputs. Perspectives: implementation, tests, test shape, documentation and code shape. Together they covered all the requirement and design groups and all 20 changed files.
- Not covered: a CI run of `tests.yml`, Graphviz versions other than 16.1.2 on macOS, and the R comparisons.
- 50 findings were authorised (4 Material, 31 Advisory, 15 Mechanical), and none was held.
- `values/lookup`, `lookup-in` and `same?` read data that can hold a sorted map or set. They do not use its comparator. They do not catch the exception, because the coding standard does not permit that for control flow. `lookup` also accepts a Java `SortedMap`, which has the same fault.
- `same-elements?` in `settings` is unchanged: a comparison of sorted sets gave false and did not throw with Clojure 1.10.3, 1.11.4 and 1.12.4.
- Not corrected, because the review did not name it: an ID or a path element that is itself a map is compared with `=`. Such a comparison with a sorted map can still throw.
- Verification of the Material and Advisory corrections: the code was altered in memory for each finding that names an alteration, and the related test failed each time. `:all` (1159 tests), `:graphviz` (1 test), `check-warnings`, `bb code-lint`, `bb code-format check`, `bb link-lint` and `git diff --check` pass. The `:ess-id` line is in both views of the README example.
- Mechanical corrections: all are made. The `contains?` part of CS-10 did not apply, because the TS-14 correction removed that text. With the rule order exchanged in memory, the new rule order case failed. The same final checks pass again on this code.
- Check of the corrections: five more comparisons can throw `ClassCastException` for maps as IDs, path elements or requested `-id` values, and for a Java `TreeMap` as an option value. One case was run again and it threw. The message of `a8155768` is thus too broad. The user accepted this as a limit, stated as a rule in the design. No code changed. This completes the implementation review.
