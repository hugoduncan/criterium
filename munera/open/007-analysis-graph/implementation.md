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
