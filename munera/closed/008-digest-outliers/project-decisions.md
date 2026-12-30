# Existing project commitments

The corrections in [scope](scope.md) rely on the following contracts.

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
- Keep [task 006's provenance](../../open/006-analysis-provenance/task-decisions.md)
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

The [validation policy](../../../design/validation.md) permits the existing
Malli instrumentation in development and tests. Keep the Kaocha hooks active.

Raw samples require a positive integer batch size. Check that requirement
where the sample type is known. A digest can be unbatched. Both sources
produce `:criterium/stats`, so a standalone stats entry cannot establish
which source supplied it. Check any non-nil batch size there without adding
source tags, consulting provenance or inventing a batch size.
