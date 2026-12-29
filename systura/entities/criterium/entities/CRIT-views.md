# CRIT-views View pipeline

Revision: 1

## Definition

The view pipeline resolves report specifications and runs each view with the
same viewer selection and data map. It flushes the viewer after the last view.

## Boundary

The pipeline ignores individual view return values. It returns the flush
result if truthy and otherwise the input map. It does not feed the output of
one view into the next.

## Identity rationale

The report can change without recomputing statistics. For example, two views
can show the same samples as a table and a histogram.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/bench.clj`: `view`
- `bases/criterium/src/criterium/benchmark.clj`: `->view`
- `bases/criterium/src/criterium/view.clj`: `def-multi-view`, `flush-viewer`

## Relationships

### accepts CRIT-data-map

Each view reads the entries for its own report.

### uses CRIT-viewer

The viewer keyword selects the rendering methods and the final flush
behaviour.
