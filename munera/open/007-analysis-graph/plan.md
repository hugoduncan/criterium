# Analysis graph: implementation plan

A benchmark user must be able to trace a statistic to its measurements in a
Graphviz diagram. Use the [design](design.md) and do the [steps](steps.md) in
order. The design sections are the contracts. This plan names them and does
not repeat them.

## Artifacts

| Artifact | Change |
| --- | --- |
| `bases/criterium/src/criterium/analysis_graph.clj` | New namespace `criterium.analysis-graph`, alias `analysis-graph`. Public: `graph`, `dot`. All other vars are private. |
| `bases/criterium/test/criterium/analysis_graph_test.clj` | New namespace `criterium.analysis-graph-test`. |
| `README.ALPHA.md` | Usage, after the provenance text of the Analysis section. |
| `.github/workflows/tests.yml`, `.github/workflows/release.yml` | Install Graphviz in each job that runs the tests. |
| `.claude/CLAUDE.md` | Name Graphviz as a necessary tool. |

No other production namespace changes. The namespace requires only
`clojure.string`. It does not require `criterium.analyse`, the views or a
viewer. It needs the type hierarchy for `isa?` only. The hierarchy is global,
and the namespaces that produce the data have already loaded it. `tests.edn`
needs no change: its paths and the `-test$` pattern already include the new
files. `CHANGELOG.md` is generated and is not edited.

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
  has `:kind`, `:from`, `:to`, and for an input edge `:role` and `:path`.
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
shape, a missing path, special characters. Each test also asserts that the
input data map is `=` to itself before the call and that no entry was added
(the functions are pure; one such check in slice 1 is sufficient).

Before each of slices 4 and 5, print the retained record and result of each
analysis that the slice reads, and take the key names from that output. The
design names some fields (`:num-bins`, `:width`, `:widths`,
`:outlier-counts`) and describes others in words (bandwidth, grid size, mode
count, selected model). Known from the source: `:n-modes`, `:best-model`,
`:classification`, `:n-original`, `:n-effective`, `:n-points`.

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
  - Wrong shapes: `:inputs` not a map, a path not sequential, `:previous`
    not a map. The node stays, has a "not readable" line for that part, and
    the part gives no edge. The chain ends at an unreadable `:previous`. A
    nil part gives no line.
- Risk: the design does not let the graph give an execution order. Do not
  sort versions of different IDs against each other.

### 3. Values and sample metadata

Outcome: labels print values safely and show the counts on the source.

- Design: Labels (order of lines, Values, Sample metadata), and the
  wrong-shape row for a count.
- Write the two print functions (complete and bounded) first. Each later
  line uses them.
- Tests:
  - `values-test`: a quantile list of more than 8 elements prints in full
    under `:quantiles` and under a key that ends with `-quantiles`. Another
    long, deep or wide value is cut and has a mark. An ID, an edge path and
    a metric path are never cut. Bind `*print-length*` to 1 and
    `*print-namespace-maps*` to true around the call: the result does not
    change. Maps and sets with different insertion order give the same
    lines.
  - `sample-metadata-test`: 100 samples with batch size 64 give the line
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
  trace value by hand with the recorded fields, and take the field names
  from `criterium.allocation.analysis` and `criterium.collect-plan`.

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

- Design: Summaries. Depends on the `:samples` source walk of slice 3.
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
  `:n-bootstrap`; mark no test `:slow`, because the Graphviz project
  decision applies to the default suite.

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
  - `graphviz-test`: run `dot -Tsvg` on the exported text with
    `clojure.java.shell/sh`, text on standard input. If the program cannot
    start, fail with a message that names Graphviz and `dot`; do not skip.
    Require exit status 0 and empty standard error. Parse the SVG. For each
    `g` of class `node`, the `title` is the generated name and the `text`
    elements are the label lines. For each `g` of class `edge`, the `title`
    is `from->to` and the `text` elements are the label. Compare the node
    count, the multiset of edges and each line with the model from `graph`.
    Run it on the special-character record, on the empty graph and on one
    pipeline with all four option combinations.
- Checked on Graphviz 16.1.2 for this plan: the SVG has that structure and
  the special characters above return unchanged. Two facts affect the
  comparison:
  - Graphviz writes a second and later space in a run as U+00A0. Replace
    U+00A0 with a space in the SVG text and, on the model side, compare
    lines as they are. A label line that has U+00A0 in the data is thus not
    in the test data.
  - The SVG has a `DOCTYPE` with an external DTD. Configure the parser not
    to load it (`http://apache.org/xml/features/nonvalidating/load-external-dtd`
    false), so that the test needs no network.
- Do not use `-Tjson`: see the design.
- Risk: an empty label line can give no `text` element. The label rules
  give no empty line; assert this in `dot-text-test`.

### 7. Documentation, tools and final checks

Outcome: a user can find and use the export, and CI can run the test.

- `README.ALPHA.md`: a short example with
  `(analysis-graph/dot (:data (bench/last-bench)))`, the two options, `spit`
  to a file and `dot -Tsvg graph.dot -o graph.svg`. State that the export
  needs no Graphviz and runs no analysis.
- `tests.yml`, job `tests`: add an install step before the `test` step,
  `sudo apt-get update && sudo apt-get install -y graphviz` on Ubuntu and
  `brew install graphviz` on macOS, with the same `if` form as the R steps.
  The compiler-blackhole and slow steps are in the same job. `release.yml`,
  job `test`: the Ubuntu step before "Run tests". The lint job runs no
  tests and needs no change.
- `.claude/CLAUDE.md`: name Graphviz (`dot` on the path) under "Necessary
  tools", and state that the test fails without it.
- Final checks, all on the final code:
  - `clojure -M:kaocha:dev:test :all --reporter dots`
  - `bb code-lint`, `bb code-format check`, `bb link-lint`
  - `clojure -M:dev:test:check-warnings` (no reflection or boxed math
    warning from the new namespace)
  - Regression of existing views: no file under `criterium/view.clj` or
    `criterium/viewer` is in the diff of the task, and their tests pass in
    the full run.
- Limit: the workflows cannot run before a push, which needs the authority of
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
| Project decision: the test fails without `dot`; both workflows and `.claude/CLAUDE.md` | 6, 7 |
| Design failure policy: bad arguments, wrong shapes, cycles, large values | 1, 2, 3, 4, 5 |
| Validation policy: no Malli in production code | 1 (plain checks only) |

Not covered: a CI run of the changed workflows (see slice 7).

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
