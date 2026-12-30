# Analysis graph design

A pure function reads the [provenance records](../../closed/006-analysis-provenance/task-decisions.md) of a retained data map and returns DOT text. It follows the [requirements](requirements.md) and the [display choices](task-decisions.md). The export is not a view. It does not use the [CRIT-views](../../../systura/entities/criterium/entities/CRIT-views.md) dispatch, a viewer or the plan.

## Interface

`criterium.analysis-graph` has two public functions.

- `graph` takes the data map and options and returns a graph model: nodes with label lines, and edges with a kind, role and path. The model is plain data. Other formats can use it later. Its shape is not a compatibility commitment.
- `dot` takes the same arguments and returns the DOT text of that model.

The options are `:detail` (`:detailed` by default, or `:differences`) and `:summaries?` (false by default). Each option changes label lines only. The nodes and edges are the same for all four combinations.

README.ALPHA.md documents `dot` with the `:data` of `criterium.bench/last-bench`, and the Graphviz command that renders the text.

## Concepts

**Record.** A record is one `:provenance` map. The record of an entry is its current version. Each `:previous` link gives one earlier version of the same ID, without its result. Follow the links in a loop, not by recursion.

**Shown entry.** A top-level entry is shown if it has `:provenance`, or if its ID is `:samples`, `:domain` or `:call-tree`. All other entries are ignored, including viewer output. A data map with no shown entry gives a graph with no nodes.

**Nodes.** Each node has one of these kinds. The label states the kind in words. The style is an aid only.

| Kind | Identity | When |
| --- | --- | --- |
| Entry | ID | A shown entry |
| Earlier version | ID and position in the chain | Each `:previous` record |
| Path source | Full path | An input path that is present and does not start at a shown entry |
| Missing source | Full path | An input path that is not present now |
| Unrecorded earlier value | ID | A record reads its own ID and has no `:previous` |
| Version not recorded | ID | An ID with an earlier version has a reader with a different ID |

**Input edge.** Each role and path in `:inputs` gives one edge from a source node to the record that read it. The label is the role. It includes the path when the path is longer than the ID of the source node. Two roles on one path give two edges. Find the source with the first rule that applies:

1. The path starts with the ID of the reading record. The source is the previous record in the chain. If there is none, it is the unrecorded earlier value. The paths refer to the data map before the step, thus this is known.
2. The path is not present in the data map. The source is a missing source.
3. The path starts at a shown entry with no earlier version. The source is that entry.
4. The path starts at a shown entry with one or more earlier versions. The source is the "version not recorded" node of that ID.
5. Otherwise the source is the path source, for example `[:capture :trace]`.

**Version edges.** A "replaced by" edge goes from each earlier version to the next version. A "possible version" edge goes from each version of an ID to its "version not recorded" node. These are not input edges and have no role.

## Labels

A label is a sequence of lines, in this order: ID or path with the kind, operation (`:analysis`), `:type` of the retained value, sample metadata, settings, summaries. Print each value with bounded length, depth and number of characters. The export reads only the provenance and the named fields below. It does not read `:metric->values`, `:metric->digest` or an ignored entry.

**Sample metadata.** Show it on an entry or path source that has no provenance and whose `:type` is metric samples or a digest. Use `isa?` for the type. Show `:num-samples`, `:batch-size` and `:eval-count` when present. If `:eval-count` is absent and the other two are present, show their product as evaluations, with the factors: "100 samples × 64 evaluations per sample = 6,400 evaluations". Do not read a count from a digest structure. Do not show a line for an absent field. A derived entry such as `:log-samples` shows its type only. Thus a samples entry that a step replaced shows no counts: its source is not retained.

**Settings.** `:options` holds the effective values. Settings do not depend on `:summaries?`. `:by-metric` gives one line for each metric. Apply the same rules to its inner keys.

- Detailed shows each effective key.
- Differences shows an effective key if it is in `:requested`, or if it is `:seed`, `:method`, a key that ends with `-method`, `:n-bootstrap` or `:bootstrap-size`.
- Both views compare each requested key with its effective values: the top-level value and each per-metric value. A value that differs gives "requested X, used Y". A key with no effective value gives "requested X, effective value not recorded".
- Do not show a requested key that is `:id` or ends with `-id` when its value is the ID of the record or the path of one of its recorded inputs. The graph shows these. A requested `:ess-id` with no ESS input is thus shown as not recorded.
- Two collections are equal if `=` is true, or if one is a set and both have the same elements. Thus requested `[0.99]` shows with the full effective list, and a metric set does not show as a difference.

**Summaries.** With `:summaries?`, an entry adds lines by metric from the retained result, selected by its `:type`. An absent field gives no line and is never zero.

- Outliers: the total and each positive class from `:outlier-counts`. A metric with no counts shows "not recorded". The unit is "estimated observations" when the `:samples` source of the record resolves to a digest, and "samples" when it resolves to metric samples. Otherwise the line says that the unit is not determined. Do not count the indices in `:outliers`.
- Histogram: bin count, and the bin width when all widths agree within a relative tolerance. KDE: bandwidth and grid size. Modes: mode count. Autocorrelation classification: the classification. Effective sample size: the effective and the original count. Distribution fit: the selected model.
- Scale of a width or bandwidth: follow the `:samples` input. A source without provenance gives "per batch of N evaluations", "per evaluation" for batch size 1, or "sample scale, batch size not recorded". A `:transform-log` record gives "logarithm of" the scale of its own source. Any other case, including a version that is not recorded, gives "scale not determined".

## DOT text

Write a `digraph`. Node names are generated (`n0`, `n1`), never taken from the data. Each label is a double-quoted string on a box node, not an HTML-like label or a record shape. Escape the backslash and the double quote, and end each line with a line-end escape. A spike with Graphviz 16.1.2 showed that such a label keeps quotes, backslashes, `\N`, angle brackets and braces as text, and that an empty `digraph` is valid. Sort nodes and edges by identity, so equal data gives equal text.

## Data and failures

The data map is the only input. It is not trusted beyond the type of its top level: a custom step can record any provenance. All records are realised: tens of nodes, and one line for each option and metric. The output is one string.

| Condition | Policy |
| --- | --- |
| The data is not a map, or an option key or value is unknown | Throw `ex-info` before any work. The caller made the error. |
| `:provenance`, `:inputs` or `:previous` is not a map, or a path is not sequential | Keep the node. Add a line "not readable" for that part. Add no edge for it. Stop the chain there. |
| Recorded path is absent | Missing source node (rule 2). |
| A value is large, deep or lazy | Bounded print. |
| Graphviz is not installed | No effect. The export does not call it. |

The export changes no state and has no recovery. Production code uses plain checks, not Malli, as the [validation policy](../../../design/validation.md) requires.

Limit: the graph reports records. It cannot see a write that left no record, such as a custom step that replaces an entry without provenance.

## Decisions

Inherited: record paths and roles, requested and effective options ([task 006](../../closed/006-analysis-provenance/task-decisions.md)); display choices ([task decisions](task-decisions.md)); digest counts ([task 008](../../closed/008-digest-outliers/requirements.md)). New for the project: tests need Graphviz ([project decisions](project-decisions.md)).

| Decision | Alternative | Reason |
| --- | --- | --- |
| Pure function outside the views | A `:dot` viewer | A viewer runs for its effects during `bench`. The task exports a retained result and must not alter reports. |
| Model, then DOT | Write the text directly | Tests count nodes and edges without a DOT parser. Later formats use the model. Cost: one more public shape. |
| A node for each earlier version | A mark on the current entry | A step that replaces its own ID needs a distinct source. One rule serves all records. Cost: more nodes on reuse. |
| "Version not recorded" node | An edge from the latest version with a note | An arrow from the latest version reads as a claim. Cost: one node for each such ID. |
| Source by first path element, else full path | A node for each distinct path | Shared sources stay shared. The edge keeps the full path. |
| Evaluation product from recorded fields | Recorded `:eval-count` only | Both factors are recorded. A missing factor gives no product. |
| Key rule for the differences view | A list of keys for each operation | Custom steps need no registration. Cost: a method key with another name shows only in the detailed view. |
| Quoted labels | HTML-like labels | Two escapes are sufficient. Cost: no text styles in a label. |
| Graphviz check fails without `dot` | Skip when absent | A skipped check gives no evidence. Cost: developers and CI install Graphviz. |

## Coverage

| Requirement | Design |
| --- | --- |
| Export a retained result; no rerun; input unchanged | Interface; pure functions |
| Graphviz accepts the text; special characters | DOT text; test with `dot` |
| Viewer output and observations are not labels; starting entry; empty graph | Shown entry; Labels |
| Five nodes, seven edges; shared sources; `:q` as `:quantiles` only for outliers | Input edge, rule 3 |
| `:a/q` and `:b/q`; `[:capture :trace]`; no skipped steps | Identity by ID or full path; rule 5; records only |
| Missing source; replacement; own ID; no execution order | Rules 1, 2 and 4; version edges |
| Counts on the source; 6,400 evaluations; digest | Sample metadata |
| Resample counts by metric; seed 42 | Settings, `:by-metric` |
| Views C and B; requested and effective; request without effect; E | Settings |
| Summaries independent; both views; digest counts; scales | Interface; Summaries |
| Usage documentation | Interface |

Not decided here, and not blocking: the retained field names of raw and digest histograms, the print bounds and the tolerance. The plan confirms them against the code.

Ready to plan.
