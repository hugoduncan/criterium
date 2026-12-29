# CRIT-bench-plan Benchmark plan

Revision: 1

## Definition

A resolved benchmark plan specifies how to collect, analyse and present
measurements. It also selects a viewer and the path of the value to return.

## Boundary

`options->bench-plan` combines user options, preset settings and defaults. A
preset alone need not be a complete plan. The subject and the clock built into
its harness are separate.

## Identity rationale

The same measurement code can run with different sampling and reporting
policies.

## Kind labels

- configuration
- data

## Source locators

- `bases/criterium/src/criterium/bench.clj`: `options->bench-plan`
- `bases/criterium/src/criterium/bench/config.clj`: `config-map`
- `bases/criterium/src/criterium/bench_plans.clj`: `default`, `one-shot`

## Relationships

### uses CRIT-viewer

The viewer choice sets the default return path as well as the presentation
target.
