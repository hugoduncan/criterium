# CRIT-data-map Data map

Revision: 1

## Definition

A data map associates entry IDs with evidence and derived results. Analysis
steps can look up one entry and add another under a distinct ID. Views select
the entries they need.

## Boundary

The starting entries depend on the producer. A controlled run starts with
`:samples`, a domain analysis with `:domain` and a call graph with
`:call-tree`. The outer plan and the value returned to the caller are
separate.

## Identity rationale

An entry ID lets two analyses of the same measurements coexist, for example
`:stats` and `:log-stats`. A viewer can read either without running the
benchmark again.

## Kind labels

- data

## Source locators

- `bases/criterium/src/criterium/util/helpers.clj`: `data-entry-map`, `get-generic-data-entry`
- `bases/criterium/src/criterium/bench.clj`: `bench-measured`
- `bases/criterium/src/criterium/domain/analysis.clj`: `analyse-domain`
- `bases/criterium/src/criterium/call_graph.clj`: `bench-call-graph`

## Relationships

### uses CRIT-transforms

For entries with source IDs, the map supplies the chain of entries needed to
interpret their values.
