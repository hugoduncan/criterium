# criterium Benchmark an expression

## Purpose

Show how Criterium derives its reports from an expression, and what each report can
rely on.

## Subject

The Criterium project, read at commit 32cde18.

## Scope

The expression benchmark (`bench`) with the `:with-jit-warmup` collection plan
and the default analysis pipeline.
The model describes existing code. It omits the one-shot plan, domain analysis, call
graphs, JVM event counts, shape statistics and the details of each viewer.

The [Criterium entity model](../../entities/criterium/model.md) defines the
`CRIT` IDs. A value can name its type by ID. Each operation names the general
operation that performs that part of the work. For example, `warm-up` and
`collect-samples` are distinct steps in controlled collection (`CRIT-collection`).
