# CRIT-collection Controlled collection

Revision: 1

## Definition

Controlled collection schedules evaluations and gathers observations. With JIT
warmup it estimates cost, adjusts sample counts, warms the code and sizes the
measurement batches from warmup timings. One-shot collection instead takes one
sample with a batch size of one.

## Boundary

The scheme controls garbage collection and which phases to retain. It does not
compute confidence intervals or render results.

## Identity rationale

The schedule determines which evaluations contribute to the reported samples.
It can change without altering the observation stages.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/bench.clj`: `collect-data-map`
- `bases/criterium/src/criterium/collect_plan.clj`: `collect`, `collected-data-map`
- `bases/criterium/src/criterium/collect.clj`: `warmup`, `collect-arrays`

## Relationships

### accepts CRIT-collect-plan

The scheme selects the collection procedure.

### accepts CRIT-collector-config

The requested stages determine the collector to build.

### accepts CRIT-measured

The scheme requests input state for the relevant phase.

### uses CRIT-collector

The collector observes each measurement batch. The warmup scheme can defer
conversion of the observations until sampling ends.

### returns CRIT-data-map

The `:samples` entry holds the measurement series. The plan can retain
estimation, warmup and final GC entries separately.
