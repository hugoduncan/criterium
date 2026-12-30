# Analysis graph

A benchmark user can inspect one result entry at a time. Show how the entries fit together in a Graphviz diagram of a retained result. The user must be able to trace a statistic to its inputs, see which options took effect and tell how many samples and evaluations per sample the measurement represents when those fields are present.

Use the IDs and input roles of [CRIT-data-map](../../../systura/entities/criterium/entities/CRIT-data-map.md) and the records of [task 006](../../closed/006-analysis-provenance/task-decisions.md). A plan can include steps that [CRIT-analysis](../../../systura/entities/criterium/entities/CRIT-analysis.md) skipped. Do not infer those steps or claim a particular input version when a path is ambiguous. Distinguish [CRIT-samples](../../../systura/entities/criterium/entities/CRIT-samples.md) from [CRIT-digest](../../../systura/entities/criterium/entities/CRIT-digest.md). A digest need not record a batch size.

Show detailed settings by default. Offer a shorter view. Both must show when a requested setting differs from the one used. Let the user add brief result summaries, such as outlier counts by metric, to either view. Leave statistical estimates and confidence intervals to existing reports.

Read the result without repeating collection or analysis. Preserve existing [CRIT-views](../../../systura/entities/criterium/entities/CRIT-views.md) and their output. Start with DOT export. Rendering in a notebook and other graph formats can wait.
