# Analysis provenance

A user who inspects a benchmark can see the requested plan but cannot verify all the inputs of a reported statistic. Record what each built-in analysis used on the result itself, including the information needed to repeat randomized analyses on retained inputs. Include the related allocation, call tree and domain pipelines.

Preserve ordered operations, optional no-ops and distinct IDs in [CRIT-analysis](../../../systura/entities/criterium/entities/CRIT-analysis.md) and [CRIT-data-map](../../../systura/entities/criterium/entities/CRIT-data-map.md). Do not change collection or views. Arbitrary user functions own their outputs. Do not archive raw data or promise replay across library versions.
