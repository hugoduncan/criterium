# Analysis graph design

A pure function reads the [provenance records](../../closed/006-analysis-provenance/task-decisions.md) of a retained data map and returns DOT text. It follows the [requirements](requirements.md) and the [display choices](task-decisions.md). The export is not a view. It does not use the [CRIT-views](../../../systura/entities/criterium/entities/CRIT-views.md) dispatch, a viewer or the plan.

## Interface

`criterium.analysis-graph` has two public functions.

- `graph` takes the data map and options and returns a graph model: nodes with label lines, and edges with label lines, a kind, a role and a path. The model is plain data. Other formats can use it later. Its shape is not a compatibility commitment.
- `dot` takes the same arguments and returns the DOT text of that model.

The options are `:detail` (`:detailed` by default, or `:differences`) and `:summaries?` (false by default). Each option changes label lines only. The nodes and edges are the same for all four combinations.

README.ALPHA.md documents `dot` with the `:data` of `criterium.bench/last-bench`, and the Graphviz command that renders the text.

## Concepts

**Record.** A record is one `:provenance` map. The record of an entry is its current version. Each `:previous` link gives one earlier version of the same ID, without its result. Follow the links in a loop, not by recursion.

**Shown entry.** A top-level entry is shown if it has `:provenance`, or if its ID is `:samples`, `:domain` or `:call-tree`. All other entries are ignored, including viewer output: they get no node of their own, and the export reads them only at a recorded input path. A data map with no shown entry gives a graph with no nodes.

**Replaced ID.** An ID is replaced if its current record has a `:previous` or reads its own ID. `:samples`, `:domain` and `:call-tree` are also replaced if they have a record, because collection writes them without one. The recorder does not mark the loss of a value that had no record, thus `:previous` alone is not sufficient.

**Nodes.** Each node has one of these kinds. The label states the kind in words. The style is an aid only.

| Kind | Identity | When |
| --- | --- | --- |
| Entry | ID | A shown entry |
| Earlier version | ID and position in the chain | Each `:previous` record |
| Path source | Full path | Rule 5 below selects it |
| Missing source | Full path | Rule 2 below selects it |
| Unrecorded earlier value | ID | A record reads its own ID and has no readable `:previous` |
| Version not recorded | ID | Rule 4 below selects it |

**Input edge.** Each role and path in `:inputs` gives one edge from a source node to the record that read it. The label is the role. It includes the path when the path is longer than the ID of the source node. Two roles on one path give two edges. Find the source with the first rule that applies:

1. The path starts with the ID of the reading record. The source is the previous record in the chain. If there is none, it is the unrecorded earlier value. The paths refer to the data map before the step, thus this is known.
2. The path gives nil or false in the data map. The source is a missing source. The recorder uses the same test for a present input.
3. The path starts at a shown entry whose ID is not replaced. The source is that entry.
4. The path starts at a shown entry whose ID is replaced. The source is the "version not recorded" node of that ID.
5. Otherwise the source is the path source, for example `[:capture :trace]`.

**Version edges.** A "replaced by" edge goes from each earlier version to the next version. A "possible version" edge goes from each version of an ID to its "version not recorded" node, if that node exists. The unrecorded earlier value is a version in both cases. These are not input edges and have no role.

## Labels

A label is a sequence of lines, in this order: ID or path with the kind, operation (`:analysis`), `:type` of the retained value, sample metadata, settings, summaries. The export reads only the provenance and the named fields below. It does not read `:metric->values` or `:metric->digest`.

**Values.** Print values in readable form, as `pr` does. The print settings of the caller have no effect. Print these in full: the ID or path of a node, the path of an edge, the metric path of a line, and a quantile list. A quantile list is the value of `:quantiles` or of a key that ends with `-quantiles`. Print each other value with bounded length, depth and number of characters, and mark each cut. Compare and sort complete values, before any cut. Sort setting and metric lines, and the elements of maps and sets, by their printed form.

**Sample metadata.** It applies to a value whose `:type` is metric samples, a digest or an allocation trace. Use `isa?` for the type. Show `:num-samples`, `:batch-size` and `:eval-count` when present. If `:eval-count` is absent and the other two are numbers, show their product as evaluations, with the factors: "100 samples × 64 evaluations per sample = 6,400 evaluations". Do not read a count from a digest structure. Do not show a line for an absent field.

- A path source, or an entry without provenance, shows its metadata.
- An entry with provenance, such as `:log-samples`, shows its type only when its `:samples` source is an entry or path source of one of these types. Otherwise no source shows the counts, for example after a step replaced `:samples` in place. The entry then shows the fields that it retained. If the source is an earlier version, apply this test to the `:samples` source of that version.
- An allocation trace can be inside a shown entry, for example at `[:samples :allocation-trace]`. If a recorded input path gives such a trace, the node of that entry gets one more line, with the path and the evaluation count of the trace. These evaluations are separate from the samples.

**Settings.** `:options` holds the effective values. Settings do not depend on `:summaries?`. `:by-metric` gives one line for each metric. Apply the same rules to its inner keys. A rule about the end of a key applies to keywords only.

- Detailed shows each effective key.
- Differences shows an effective key if it is in `:requested`, or if it is `:seed`, `:method`, a key that ends with `-method`, or a resample count. The resample count is `:n-bootstrap`, or `:bootstrap-size` if the record has no effective `:n-bootstrap`. A distribution fit has both, and its `:bootstrap-size` is the number of observations in each replicate.
- Both views compare each requested key with its effective values: the top-level value and each per-metric value. A value that differs gives "requested X, used Y". A key with no effective value gives "requested X, effective value not recorded".
- Do not show a requested key that is `:id` or ends with `-id` when its value is the ID of the record or a recorded input. A recorded input matches its path. A one-element path also matches its bare ID: `:logs` matches `[:logs]`. The graph shows these. A requested `:ess-id` with no ESS input is thus shown as not recorded.
- Compare two numbers by value: 50 equals 50.0. Two collections are equal if `=` is true, or if one is a set and both have the same elements. A requested map also equals a recorded list of its keys, because a regression records only the keys of `:models`. Thus requested `[0.99]` shows with the full effective list, and a metric set does not show as a difference.

**Summaries.** With `:summaries?`, an entry adds lines by metric from the retained result, selected by its `:type`. An absent field gives no line and is never zero.

- Outliers: the total and each positive class from `:outlier-counts`. The metric path is the path to the map that has this field. The unit is "estimated observations" when the `:samples` source of the record resolves to a digest, and "samples" when it resolves to metric samples. Otherwise the line says that the unit is not determined. Do not count the indices in `:outliers`.
- Histogram: bin count (`:num-bins`), and the bin width: `:width` when present, otherwise the common value if all `:widths` are equal. KDE: bandwidth and grid size. Modes: mode count. Autocorrelation classification: the classification. Effective sample size: the effective and the original count. Distribution fit: the selected model.
- Scale of a width or bandwidth: follow the `:samples` input. A source without provenance gives "per batch of N evaluations", "per evaluation" for batch size 1, or "sample scale, batch size not recorded". A `:transform-log` record gives "logarithm of" the scale of its own source. Any other case gives "scale not determined". This includes a version that is not recorded, and a walk that returns to a record.

## DOT text

Write a `digraph`. Node names are generated (`n0`, `n1`), never taken from the data. Each label is a double-quoted string on a box node, not an HTML-like label or a record shape. Apply these rules to the text of node and edge labels:

- Show a line break that remains after readable printing, for example in a keyword, as the visible text `\n` or `\r`.
- Then escape `&` as `&amp;`, the backslash and the double quote. Without the first escape, Graphviz shows the ID `:a&lt;b` as `:a<b`.
- End each line with a line-end escape.

In a trial with Graphviz 16.1.2, node and edge labels kept quotes, backslashes, `\N`, angle brackets, braces and `&lt;` as text. An empty `digraph` was valid.

Sort nodes by kind, then by printed identity. Sort edges by kind, source, target, role and path, also in printed form. Thus the text does not depend on the iteration order of maps and sets.

## Data and failures

The data map is the only input. It is not trusted beyond the type of its top level: a custom step can record any provenance. A record must be finite, because some values are printed in full. The usual size is tens of nodes, and one line for each option and metric. The output is one string.

| Condition | Policy |
| --- | --- |
| The data is not a map, or an option key or value is unknown | Throw `ex-info` before any work. The caller made the error. |
| A part of a record, or a named field, is present but has the wrong shape. Examples: `:options` is not a map, a path is not sequential, a count is not a number | Keep the node and its other parts. Add a line "not readable" for that part, and no edge for it. An unreadable `:previous` ends the chain. A nil part is absent, not unreadable. |
| The scale walk returns to a record that it visited | "Scale not determined". Custom records can name each other as `:samples`. |
| Recorded path is absent | Missing source node (rule 2). |
| A value is large or deep | Bounded print with a mark, except the values that must be complete. |
| Graphviz is not installed | No effect. The export does not call it. |

The export changes no state and has no recovery. Production code uses plain checks, not Malli, as the [validation policy](../../../design/validation.md) requires.

Limits:

- Entry IDs and the elements of recorded paths must not be maps, and option values must not contain Java sorted maps. Otherwise the export can throw `ClassCastException`. It then returns no graph. The rule includes the IDs of ignored entries. The analyses of Criterium obey it. The user accepted this limit.
- The graph reports records. It cannot see a write that left no record, such as a custom step that replaces an entry without provenance.
- The graph stops at the domain. A domain step records the source paths of each run in its `:by-run` option, not as inputs. The detailed view prints this option as one bounded value, and can cut most of the paths.

## Decisions

Inherited: record paths and roles, requested and effective options ([task 006](../../closed/006-analysis-provenance/task-decisions.md)); display choices ([task decisions](task-decisions.md)); digest counts ([task 008](../../closed/008-digest-outliers/requirements.md)). New for the project: the Graphviz test has its own suite ([project decisions](project-decisions.md)).

| Decision | Alternative | Reason |
| --- | --- | --- |
| Pure function outside the views | A `:dot` viewer | A viewer runs for its effects during `bench`. The task exports a retained result and must not alter reports. |
| Model, then DOT | Write the text directly | Tests count nodes and edges without a DOT parser. One test reads labels from the output of `dot`. Later formats use the model. Cost: one more public shape. |
| A node for each earlier version | A mark on the current entry | A step that replaces its own ID needs a distinct source. One rule serves all records. Cost: more nodes on reuse. |
| "Version not recorded" node | An edge from the latest version with a note | An arrow from the latest version reads as a claim. Cost: one node for each such ID. |
| Source by first path element, else full path | A node for each distinct path | Shared sources stay shared. The edge keeps the full path. |
| Evaluation product from recorded fields | Recorded `:eval-count` only | Both factors are recorded. A missing factor gives no product. |
| Key rule for the differences view | A list of keys for each operation | Custom steps need no registration. Cost: a method key with another name shows only in the detailed view, and `:bootstrap-size` needs a condition because it has two meanings. |
| Quoted labels | HTML-like labels | Three escapes are sufficient. Cost: no text styles in a label. |
| Graphviz check in its own `:graphviz` suite, which fails without `dot` | In `:all`; or skip when absent | User decision. The external tool does not become a condition of the main tests or the release. A skipped check gives no evidence. Cost: the release workflow does not do this check. |
| Hand-written data maps in the Graphviz test | Real analyses, with the test helpers on the `:validation` classpath | The suite checks the text, not the analyses. The `:all` tests check the model on real analyses. The classpath of the R tests does not change. |

## Coverage

| Requirement | Design |
| --- | --- |
| Export a retained result; no rerun; input unchanged | Interface; pure functions |
| Graphviz accepts the text; special characters | DOT text. Tests in `:all` check the exact text and the escapes. A test in the `:graphviz` suite exports special characters, renders SVG with `dot`, and compares the nodes, edges and labels with the model. Do not use the `text` fields of the JSON output: they cut text that has backslashes |
| Viewer output and observations are not labels; starting entry; empty graph | Shown entry; Labels |
| Five nodes, seven edges; shared sources; `:q` as `:quantiles` only for outliers | Input edge, rule 3 |
| `:a/q` and `:b/q`; `[:capture :trace]`; no skipped steps | Identity by ID or full path; rule 5; records only |
| Missing source; replacement; own ID; no execution order | Replaced ID; rules 1, 2 and 4; version edges |
| Counts on the source; 6,400 evaluations; digest | Sample metadata |
| Resample counts by metric; seed 42 | Settings, `:by-metric` |
| Views C and B; requested and effective; request without effect; E | Settings |
| Summaries independent; both views; digest counts; scales | Interface; Summaries |
| Usage documentation | Interface |

The `:graphviz` suite selects only namespaces that end with `-graphviz-test`, in `bases/criterium/validation`. The `:validation` suite selects `-validation-test`, thus neither suite runs the tests of the other.

Not decided here, and not blocking: the numbers for the print bounds. The plan chooses them.

Ready to plan.
