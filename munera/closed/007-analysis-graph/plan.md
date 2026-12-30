# Analysis graph: implementation plan

A benchmark user must be able to trace a statistic to its measurements in a
Graphviz diagram. Use the [design](design.md) and do the [steps](steps.md) in
order. The design sections are the contracts. This plan names them and does
not repeat them.

## Artifacts

| Artifact | Change |
| --- | --- |
| `bases/criterium/src/criterium/analysis_graph.clj` | New namespace `criterium.analysis-graph`, alias `analysis-graph`. Public: `graph`, `dot`. All other vars are private. |
| `bases/criterium/src/criterium/analysis_graph/values.clj` | New namespace `criterium.analysis-graph.values`: the print and sort functions. Internal. |
| `bases/criterium/src/criterium/analysis_graph/settings.clj` | New namespace `criterium.analysis-graph.settings`: the settings lines. Internal. |
| `bases/criterium/src/criterium/analysis_graph/summaries.clj` | New namespace `criterium.analysis-graph.summaries`: the result lines. Internal. |
| `bases/criterium/src/criterium/analysis_graph/dot_text.clj` | New namespace `criterium.analysis-graph.dot-text`: the DOT text of a model. Internal. |
| `bases/criterium/test/criterium/analysis_graph_test.clj` | New namespace `criterium.analysis-graph-test`, in `:all`. |
| `bases/criterium/test/criterium/analysis_graph/` | `values_test.clj` for the print functions, `settings_test.clj` for slice 4 and `summaries_test.clj` for slice 5, both through `graph`. All in `:all`. |
| `bases/criterium/validation/criterium/validation/analysis_graph_graphviz_test.clj` | New namespace `criterium.validation.analysis-graph-graphviz-test`, with `graphviz-test` only. |
| `validation-tests.edn` | New suite `:graphviz`. |
| `README.ALPHA.md` | Usage, after the provenance text of the Analysis section. |
| `.github/workflows/tests.yml` | Install Graphviz before the "Validation tests" step. |
| `.claude/CLAUDE.md` | Name Graphviz as a requirement of the `:graphviz` suite, and give its command, in "Validation Tests" and in the "Testing" command block. |
| `bases/criterium/validation/README.md` | Correct "Prerequisites" and "Running Validation Tests" for the two suites. |

No other production namespace changes. The internal namespaces keep each file
below the 800 lines of the coding standard. The namespaces require only
`clojure.string` and each other. They do not require `criterium.analyse`, the
views or a viewer. They need the type hierarchy for `isa?` only. The hierarchy
is global, and the namespaces that produce the data have already loaded it.
`tests.edn` needs no change: its paths and the `-test$` pattern already include
`criterium.analysis-graph-test` and the tests of the internal namespaces, and
they do not include `bases/criterium/validation`. `release.yml` needs no change.
`CHANGELOG.md` is generated and is not edited.

## Plan decisions

The design left these to the plan. None changes the graph or its meaning.

- **Print bounds.** A bounded value prints with `*print-length*` 8 and
  `*print-level*` 3, then at most 120 characters. `pr` marks the first two
  cuts with `...` and `#`. A character cut ends with `...`. Bind each print
  var that changes the text (`*print-readably*`, `*print-dup*`,
  `*print-meta*`, `*print-namespace-maps*`, length and level) so that the
  settings of the caller have no effect.
- **Numbers.** Write counts with a comma as the thousands separator in all
  locales. Do not use the default locale.
- **Model shape.** `graph` returns `{:nodes [...] :edges [...]}`, both sorted
  as the design states. A node has `:kind`, `:identity` and `:lines`. An edge
  has `:kind`, `:from`, `:to`, `:lines`, and for an input edge `:role` and
  `:path`. The `:lines` of an input edge hold the role, with the path when the
  design requires it. The `:lines` of a version edge hold the phrase "replaced
  by" or "possible version". `dot` writes the lines of nodes and edges and
  adds no other label text, and tests read the label text from `:lines`.
  `:from` and `:to` hold the kind and identity of a node. `dot` gives the
  `n0`, `n1` names from the node order. The tests use this shape; it is not a
  public commitment.
- **Label words.** The design fixes the content of each line and some
  phrases. Use those phrases exactly. The other words are free. Tests match
  the recorded values and the fixed phrases, not full lines, except where a
  requirement gives the text.

## Test data

Make the data with the real analyses where they can produce the case:
`criterium.benchmark/->analyse` on `metrics-samples` from
`criterium.analyse-test` and `digest-samples` from
`criterium.analyse.digest-samples-test`, as `provenance_test.clj` does. Thus
the tests fail if a record or a result field changes. Write a record by hand
only for a case that the analyses cannot produce: a custom step, a wrong
shape, a missing path, special characters. `graphviz-test` is an exception: it
uses hand-written data maps only, because the `:validation` classpath does not
have these helpers. Each test also asserts that the
input data map is `=` to itself before the call and that no entry was added
(the functions are pure; one such check in slice 1 is sufficient).

Before each of slices 4 and 5, print the retained record and result of each
analysis that the slice reads, and take the key names from that output. The
design names some fields (`:num-bins`, `:width`, `:widths`,
`:outlier-counts`) and describes others in words (bandwidth, grid size, mode
count, selected model). Known from the source: `:n-modes`, `:best-model`,
`:classification`. Known from retained results: `:n-original` and
`:n-effective` are in the inner `:effective-sample-size` map of a metric. The
grid size of a KDE result is the count of its `:grid`, and `:n-points` is the
effective option. A raw histogram has `:num-bins` and `:width`.

## Slices

### 1. Nodes and input edges

Outcome: `graph` returns the nodes and input edges for records with no reuse
of an ID. Labels have the first line only (ID or path, with the kind) and the
operation.

- Design: Interface, Shown entry, Nodes (entry, path source, missing source),
  Input edge rules 2, 3 and 5, the first row of Data and failures, the sort
  order of DOT text.
- Check the arguments first. Data that is not a map, an unknown option key,
  or an unknown value of `:detail` or `:summaries?` throws `ex-info` with the
  bad argument in its data.
- Tests:
  - `pipeline-test`: raw samples, quantiles `:q`, outliers, stats and
    bootstrap stats give five nodes and seven input edges. Both statistics
    have edges from the samples and from the outliers. Only the outlier node
    has an edge with role `:quantiles`. Assert the full set of
    `[from to role]`.
  - `identity-test`: `:a/q` and `:b/q` are two nodes. A trace at
    `[:capture :trace]` is one path source with that identity. Two roles on
    one path give two edges. An edge label has the path when the path is
    longer than the ID of the source.
  - `shown-entry-test`: a data map with viewer output, `:metric->values` and
    an entry with neither provenance nor a starting ID. The ignored entries
    give no node. A skipped step and an absent optional input give no node
    and no edge. Each of `:samples`, `:domain` and `:call-tree` gives a
    node without provenance. `{}` and a map with only ignored entries give
    no nodes.
  - `missing-source-test`: remove a recorded input from the data map. The
    edge comes from a missing source with the full path. A path that gives
    `false` is also missing.
  - `arguments-test`: each bad argument throws. All four option
    combinations give the same nodes (without `:lines`) and edges. Keep this
    assertion and run it on the data of each later slice.
- Risk: none significant.

### 2. Versions

Outcome: reuse of an ID never shows a false source.

- Design: Record, Replaced ID, Nodes (earlier version, unrecorded earlier
  value, version not recorded), rules 1 and 4, Version edges, and the
  wrong-shape row of Data and failures for `:inputs`, a path and `:previous`.
- Follow `:previous` with `loop`. Rule order is the contract: test a path
  that matches two rules.
- Tests (`versions-test`, one `testing` for each case):
  - Run stats two times on one ID: one earlier version, one "replaced by"
    edge, and the inputs of each version go to its own node.
  - Replace `:q` after the outlier step: the `:quantiles` edge of the
    outliers comes from the "version not recorded" node of `:q`, not from
    `:q`. Each version of `:q` has a "possible version" edge to that node.
  - A step that reads and writes its own ID, with a previous record: the
    source is the earlier version. Without one: the source is the unrecorded
    earlier value, which also has the version edges. No node has an edge to
    itself.
  - A custom step that writes `:samples` with a record: `:samples` is
    replaced, and its consumers read "version not recorded".
  - A removed path under a replaced ID is a missing source (rule 2 before
    rule 4).
  - Wrong shapes (`unreadable-record-test`): `:inputs` not a map, a path not
    sequential, `:previous` not a map. The node stays, has a "not readable" line
    for that part, and the part gives no edge. The chain ends at an unreadable
    `:previous`. A nil part gives no line.
- Risk: the design does not let the graph give an execution order. Do not
  sort versions of different IDs against each other.

### 3. Values and sample metadata

Outcome: labels print values safely and show the counts on the source.

- Design: Labels (order of lines, Values, Sample metadata), and the
  wrong-shape row for a count.
- Write the two print functions (complete and bounded) first. Each later
  line uses them.
- Tests:
  - `values-test`: the complete function never cuts. The bounded function
    cuts a long, deep or wide value and adds a mark. Both print maps and sets
    with different insertion order as the same text. Through `graph`: an ID
    and the path in the `:lines` of an edge are never cut, and the result does
    not change when the caller binds `*print-length*` to 1 and
    `*print-namespace-maps*` to true. The values of settings are in slice 4,
    because no settings line exists before it.
  - `sample-metadata-test`: the helpers record `:eval-count`. Remove it to
    get the product: 100 samples with batch size 64 then give the line
    with "100 samples × 64 evaluations per sample = 6,400 evaluations" on
    `:samples` only. No line has "observations" for this count. A
    consumer such as `:stats` has no count line. A digest states that it is
    a digest; without `:batch-size` it has no batch line and no product. A
    recorded `:eval-count` is shown and no product is calculated. A count
    that is not a number gives "not readable".
  - `derived-samples-test`: `:log-samples` after `:samples` shows its type
    only. A step that replaced `:samples` in place shows the fields that it
    retained. The same test through an earlier version.
  - `allocation-trace-test`: a recorded input at
    `[:samples :allocation-trace]` adds one line to `:samples` with that
    path and the evaluation count of the trace. A trace at
    `[:capture :trace]` shows its metadata on the path source.
  - `no-observations-test`: put a distinctive number in `:metric->values`,
    in `:metric->digest` and in a viewer output entry. No label contains it.
- Risk: allocation trace data needs the native agent to collect. Make the
  trace value by hand with the fields that
  `criterium.allocation/with-allocation-trace` records:
  `:type`, `:records`, `:thread-id`, `:eval-count` and `:elapsed-time`.

### 4. Settings

Outcome: both detail levels show the settings that the requirements name.

- Design: Settings, and the wrong-shape row for `:options`, `:requested` and
  `:by-metric`.
- Tests:
  - `bootstrap-settings-test`: seed 42, elapsed time with one outlier and
    thread allocation with none, 100 samples. Each metric line has its own
    count, 99 and 100. With 500 requested, both lines show 500. The source
    counts are the same in both cases. Detailed shows the default bootstrap
    quantiles, estimate quantiles and the minimum of 30 samples. Differences
    omits them. Both show the seed, supplied or generated.
  - `settings-values-test`, through `graph` in both views: request four
    quantiles that are not defaults, which gives nine effective values. The
    line shows all nine. The same is true for a key that ends with
    `-quantiles`. A metric path with more than 8 elements in `:by-metric` is
    not cut. Another option with a long value is cut and has a mark.
  - `requested-effective-test`: a request for `[0.99]` shows the request and
    the full effective list in both views. The digest case (E) shows
    medcouple requested and Tukey used in both views. A requested key with
    no effective value shows "effective value not recorded". A requested
    `:samples-id :logs` with input `[:logs]` gives no line. A requested
    `:ess-id` with no ESS input shows as not recorded.
  - `equality-test`: 50 and 50.0, a vector and a set of the same metrics,
    and a requested `:models` map against the recorded keys give no
    "requested" line.
  - `differences-key-test`: a custom record. `:method`, `:x-method`, `:seed`
    and `:n-bootstrap` stay. A string key that ends with `-method` does
    not. `:bootstrap-size` stays only when the record has no effective
    `:n-bootstrap`; use a distribution fit record for the other case.
  - Settings lines are equal with `:summaries?` true and false.
  - `:options` that is not a map gives "not readable" and the node keeps its
    edges.
- Checked: `metrics-samples` with two metric paths gives one elapsed time
  outlier and zero allocation outliers. Do not change the helper.

### 5. Summaries

Outcome: `:summaries? true` adds result lines and changes nothing else.

- Design: Summaries. This slice adds the walk to the origin of `:samples`.
  Slice 3 follows only the versions of one ID.
- Write one function that resolves the `:samples` source of a record to its
  origin. The outlier unit and the scale both use it. It keeps the visited
  records and stops when it returns to one.
- Tests:
  - `outlier-summary-test`: the slice 4 data gives one elapsed time outlier
    and zero allocation outliers, also with 500 resamples. A result without
    `:outlier-counts` gives no line, not zero. A digest gives the recorded
    `:outlier-counts` as "estimated observations", and the number differs
    from the number of indices in `:outliers` (use the compressed case of
    `digest_samples_test.clj`). Raw samples give "samples". A custom source
    gives the "unit not determined" text.
  - `result-summary-test`: histogram, KDE, modes, autocorrelation
    classification, effective sample size and distribution fit from the
    real analyses. Each expected value is read from the retained result in
    the test. Unequal `:widths` give no width. An absent field gives no
    line. A named field with the wrong shape, such as `:outlier-counts` or
    `:num-bins` that is not a map or a number, gives the "not readable" line,
    and the node keeps its other lines and edges.
  - `scale-test`: batch 64 gives "per batch of 64 evaluations", batch 1
    gives "per evaluation", no batch size gives the "not recorded" text.
    Through `:transform-log` the text starts with "logarithm of". A replaced
    source, and two custom records that name each other as `:samples`, give
    "scale not determined" and the call returns.
  - `independence-test`: for each detail level, the model with summaries
    off equals the model with summaries on after removal of the summary
    lines: same nodes, edges, metadata and settings lines. No label has a
    mean, a variance or a confidence interval; check with distinctive
    values from the stats and bootstrap results.
  - The grid size of a KDE record (`:n-points` in its effective options) is
    in the detailed settings with summaries off.
- Risk: the cost of the real analyses. Use small samples and a small
  `:n-bootstrap`; mark no test `:slow`, so that `:all` runs each test.

### 6. DOT text and the Graphviz check

Outcome: `dot` returns text that Graphviz accepts and that keeps each label.

- Design: DOT text; Coverage row 2; [project decision](project-decisions.md).
- Tests:
  - `dot-text-test` (no Graphviz): the text of a `digraph`, generated node
    names only, and each of the three escape rules on a hand-made record
    whose ID, role, path and option values contain a quote, a backslash,
    `\N`, a line break, `<b>`, `{a|b}`, `&lt;` and `&`. The text is equal
    for two data maps that differ only in the insertion order of maps.
    The empty graph gives a valid empty `digraph`.
  - `graphviz-test`, in the `:graphviz` suite: run `dot -Tsvg` on the exported text with
    `clojure.java.shell/sh`, text on standard input. If the program cannot
    start, fail with a message that names Graphviz and `dot`; do not skip.
    Require exit status 0 and empty standard error. Parse the SVG. For each
    `g` of class `node`, the `title` is the generated name and the `text`
    elements are the label lines. For each `g` of class `edge`, the `title`
    is `from->to` and the `text` elements are the label. Compare the node
    count, the multiset of edges with their label lines, and each node line
    with the `:lines` of the model from `graph`. Run it on the
    special-character record, on the empty graph, and, with all four option
    combinations, on one hand-written data map that gives each node kind and
    each edge kind.
- Suite: add to `validation-tests.edn` a `kaocha.type/clojure.test` suite with
  the ID `:graphviz`, the pattern `-graphviz-test$`, the test path
  `bases/criterium/validation` and the source path `bases/criterium/src`.
  Checked in a trial: it runs without R, loads only the graph test, passes
  with `dot`, and fails with exit status 1 and a message that names Graphviz
  without it. The command is
  `clojure -M:validation :graphviz --reporter dots`.
- Checked on Graphviz 16.1.2 for this plan: the SVG has that structure and
  the special characters above return unchanged. Three facts affect the
  comparison:
  - The model keeps a line break as data, and `dot` shows it as the visible
    text `\n` or `\r`. The expected line is thus the model line after the line
    break rule of the design. Write this replacement in the test; do not call
    the private function of the export. Use the ID `(keyword "a\nb")` as the
    case, because `pr` already escapes a line break in a string. Do not remove
    it from the test data. The other two escapes return unchanged.
  - Graphviz writes a second and later space in a run as U+00A0. Replace
    U+00A0 with a space in the SVG text. A label line that has U+00A0 in the
    data is thus not in the test data.
  - The SVG has a `DOCTYPE` with an external DTD. Configure the parser not
    to load it (`http://apache.org/xml/features/nonvalidating/load-external-dtd`
    false), so that the test needs no network.
- Do not use `-Tjson`: see the design.
- Risk: an empty label line can give no `text` element. The label rules
  give no empty line; assert this in `dot-text-test`.

### 7. Documentation, tools and final checks

Outcome: a user can find and use the export, and CI runs the Graphviz test.

- `README.ALPHA.md`: a short example with
  `(analysis-graph/dot (:data (bench/last-bench)))`, the two options, `spit`
  to a file and `dot -Tsvg graph.dot -o graph.svg`. State that the export
  needs no Graphviz and runs no analysis.
- `tests.yml`, job `tests`: install Graphviz next to the R install steps and
  before "Validation tests", with `sudo apt-get install -y graphviz` on Ubuntu
  (after the `apt-get update` of the R step) and `brew install graphviz` on
  macOS, with the same `if` form. "Validation tests" runs
  `clojure -M:validation` with no suite name, thus it runs `:validation` and
  `:graphviz` and its command does not change.
- `.claude/CLAUDE.md`, "Validation Tests": give the `:graphviz` command, and
  state that this suite needs Graphviz (`dot` on the path) and not R, and
  fails without it. Do not add Graphviz to "Necessary tools".
- `.claude/CLAUDE.md`, both places that give `clojure -M:validation` (the
  "Testing" command block and "Validation Tests"), and
  `bases/criterium/validation/README.md`, "Prerequisites" and "Running
  Validation Tests". These now say that the command needs only R, or that all
  its tests skip. Correct them to state that:
  - `clojure -M:validation` with no suite name also runs `:graphviz`, which
    needs `dot` and fails without it.
  - Only the R tests skip, when R or Rserve is not available.
  - `clojure -M:validation :validation` runs only the R suite.
- Final checks, all on the final code:
  - `clojure -M:kaocha:dev:test :all --reporter dots`, also with `dot` not on
    the path
  - `clojure -M:validation :graphviz --reporter dots`
  - `bb code-lint`, `bb code-format check`, `bb link-lint`
  - `clojure -M:dev:test:check-warnings` (no reflection or boxed math
    warning from the new namespace)
  - Regression of existing views: no file under `criterium/view.clj` or
    `criterium/viewer` is in the diff of the task, and their tests pass in
    the full run.
- Limit: the changed workflow cannot run before a push, which needs the authority of
  the user. The evidence at implementation is the review of the diff. Record
  this limit in `implementation.md`.

## Coverage

| Requirement or decision | Slice |
| --- | --- |
| Export from retained data; no rerun; input unchanged; works without Graphviz | 1, 6 |
| Usage documentation with `last-bench` and the render command | 7 |
| Graphviz accepts the text; special characters keep their meaning | 6 |
| Viewer output and observations are not labels; starting entry; ignored entries; empty graph | 1, 3, 6 |
| Output ID and operation; roles; five nodes and seven edges; shared sources | 1 |
| `:a/q` and `:b/q`; `[:capture :trace]`; no skipped steps or absent inputs | 1 |
| Missing source; replacement; own ID; no execution order | 1, 2 |
| Representation and counts on the source; 6,400 evaluations; digest; no invented fields | 3 |
| Resample counts by metric, 99 and 100, 500; source counts unchanged | 4 |
| Detailed and differences views; defaults; seed | 4 |
| Requested with effective; request without effective value; IDs already in the graph; `[0.99]`; E | 4 |
| Summaries off by default, independent, both views; outlier counts; missing is not zero; digest counts | 5 |
| Histogram, KDE, modes, autocorrelation, effective sample size, distribution; scales; grid size in settings | 4, 5 |
| No estimates or confidence intervals | 5 |
| Existing views and their output preserved | 7 |
| Task decisions: C default, B optional, counts on the source, summaries separate | 3, 4, 5 |
| Project decision: own `:graphviz` suite that fails without `dot`; `tests.yml`, `.claude/CLAUDE.md` and the validation README; `:all` and `release.yml` do not need it | 6, 7 |
| Design failure policy: bad arguments, wrong shapes, cycles, large values | 1, 2, 3, 4, 5 |
| Validation policy: no Malli in production code | 1 (plain checks only) |

Not covered: a CI run of the changed workflow (see slice 7).

## Evidence obligations

The task has no `implementation.md`, thus no obligation is open. No
obligation is due at plan or at implementation.

## Design points noted

These do not block the plan.

- The design names the summary fields of a KDE, the modes and the
  distribution fit in words, not by key. Implementation reads the keys from
  the retained results (see Test data).
- The design fixes some label phrases and leaves the others free (see Plan
  decisions).
- "A count is not a number" does not say if a negative or fractional count is
  readable. The plan shows each number as recorded.
- A label line whose data has U+00A0 cannot be compared through SVG. The
  export is correct for it; only the test data avoids it.
