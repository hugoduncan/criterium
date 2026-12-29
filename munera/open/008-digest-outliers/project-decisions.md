# Existing project commitments

No new project rule. The user authorised the corrections in [scope](scope.md),
not a change to the shared mechanisms below.

- [CRIT-sampled-function](../../../systura/entities/criterium/entities/CRIT-sampled-function.md)
  supplies a compressed distribution per metric through `samples-map`.
  `sampled_fn.clj` adds one observation per call. Unlike the test helper,
  it supplies neither batch size nor a sample count field. The digest weight
  gives the original population. All sampled metrics cover the same calls.
  This fix concerns nonempty compressed observations, not new support for
  empty inputs, unrelated populations or new weighting schemes.
- [CRIT-analysis](../../../systura/entities/criterium/entities/CRIT-analysis.md)
  and [CRIT-data-map](../../../systura/entities/criterium/entities/CRIT-data-map.md):
  keep ordered steps, selected metric paths, custom IDs and source links.
  Quantiles remain necessary for classification. Stats without a matching
  outlier entry remain unfiltered. Preserve errors for missing required
  inputs. Follow the classified centroids for the same observations, not
  numeric fences from another scale. For example, applying time fences
  around 100 to log values near 4.6 can leave no centroids for the filter's
  minimum and maximum. [CRIT-transforms](../../../systura/entities/criterium/entities/CRIT-transforms.md)
  changes values, not weights. The log transform keeps centroid order;
  `bench_plans.clj` illustrates reuse of a classification for log stats.
  No matching of unrelated distributions.
- Keep [task 006's provenance](../006-analysis-provenance/task-decisions.md)
  on derived entries. Preserve actual input roles and requested versus
  effective options. Digest classification remains Tukey even for a
  medcouple request (`provenance_test.clj`, `actual-inputs-test`). The
  weight is part of the existing digest input, not another analysis step.
- [CRIT-viewer](../../../systura/entities/criterium/entities/CRIT-viewer.md)
  and [CRIT-views](../../../systura/entities/criterium/entities/CRIT-views.md):
  pass corrected numbers through the existing result to the selected view.
  Keep dispatch, the shared input map, flush and return behaviour. Do not
  change `report` or catch unrelated errors. `viewer/common/core.clj` reads
  positive severity counts for pprint, Portal and Kindly. Significance uses
  their presence, not their magnitude.

## Validation at the source

The instrumented `->stats-map` and `stats` helpers use `stats-map` in
`development/src/criterium/schema.clj`. It requires a positive batch size,
but `analyse/stats` passes nil for an unbatched digest. This can stop the
sampled-function path before printing. Account for that valid digest case
at the validation boundary, not by inventing batch metadata, relaxing raw
validation or disabling instrumentation. `schema_test.clj` rejects zero;
`tests.edn` enables the helpers through the Kaocha hooks.
