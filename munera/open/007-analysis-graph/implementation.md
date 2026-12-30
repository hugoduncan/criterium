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
