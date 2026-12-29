# CRIT-collect-plan Collection plan

Revision: 1

## Definition

The collection plan specifies the sampling scheme and its controls. A one-shot
plan requests one measured invocation after any throwaway invocations. A JIT
warmup plan sets targets for estimation, warmup and measurement.

## Boundary

Target batch time and the time budget guide sample counts. They do not impose
a deadline. The plan does not specify how to read a metric.

## Identity rationale

A change to how often Criterium runs the subject need not change what it
observes in each batch.

## Kind labels

- configuration
- data

## Source locators

- `bases/criterium/src/criterium/collect_plan/config.clj`: `collect-plan-config`
- `bases/criterium/src/criterium/collect_plan/impl.clj`: `limit-samples`

## Relationships

### part-of CRIT-bench-plan plan

The `:collect-plan` specification governs controlled sampling.
