# CRIT-domain Benchmark domain

Revision: 1

## Definition

A domain is an immutable collection of benchmark results with coordinates. A
coordinate can be a label or a map of axis values, such as input size and
implementation. Adding a run at an existing coordinate replaces that run.

## Boundary

The domain records the runs. It does not prescribe how to execute them or how
to compare them.

## Identity rationale

A single run cannot show how time changes with input size. The coordinates let
analyses compare like inputs across implementations.

## Kind labels

- data

## Source locators

- `bases/criterium/src/criterium/domain/types.clj`: `domain`, `add-run`, `select`

## Relationships

### uses CRIT-data-map

Each run pairs its coordinate with the benchmark data under `:data`, not just
the expression value.
