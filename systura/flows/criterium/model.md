# criterium Benchmark an expression

## Purpose

Show how Criterium derives its reports from an expression, and what each report can
rely on.

## Subject

The Criterium project, read at commit 32cde18.

## Scope

The macro `bench` with the collect plan `:with-jit-warmup` and the default analysis.
The model describes existing code. It omits the one-shot plan, domain analysis, call
graphs, JVM event counts, shape statistics and the details of each viewer.
