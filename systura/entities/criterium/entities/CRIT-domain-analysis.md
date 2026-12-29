# CRIT-domain-analysis Domain analysis

Revision: 1

## Definition

Domain analysis extracts metrics across coordinates. A domain plan can group
runs, compare implementations or fit candidate complexity models. It also
selects views and a return path.

## Boundary

This operation compares results across runs. It does not estimate the
distribution of timings within one run or require new measurements.

## Identity rationale

The same domain can answer different questions, such as which implementation
is faster at one size and how its time grows across sizes.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/domain/analysis.clj`: `analyse-domain`, `extract`, `compare-by`, `fit-complexity`, `->domain-view`
- `bases/criterium/src/criterium/domain_plans.clj`

## Relationships

### accepts CRIT-domain

The domain supplies the coordinates and data for the comparison.

### uses CRIT-viewer

Domain views share the viewer dispatch and flush mechanism with single-run
reports.

### returns CRIT-data-map

Without a selected return path the caller gets the domain and derived entries.
A path can select just the viewer output or another value.
