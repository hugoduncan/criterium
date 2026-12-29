# CRIT-collector-config Collector configuration

Revision: 1

## Definition

The collector configuration selects observation stages and one terminal stage.
For example, a memory stage can surround the elapsed time terminal.

## Boundary

This is the pipeline specification. The collector builds the executable
pipeline and selects the matching metric definitions.

## Identity rationale

Controlled benchmarks and function wrappers can select the same observations
without sharing a sampling schedule.

## Kind labels

- configuration
- data

## Source locators

- `bases/criterium/src/criterium/bench/config.clj`: `metric-ids->collector-config`
- `bases/criterium/src/criterium/collect_plan/config.clj`: `ensure-pipeline-stages`
- `bases/criterium/src/criterium/collector_configs.clj`

## Relationships

### part-of CRIT-bench-plan plan

The resolved plan carries the pipeline specification under
`:collector-config`.

### uses CRIT-collect-plan

During plan resolution the scheme determines which stages must be present,
even if the caller did not request them.
