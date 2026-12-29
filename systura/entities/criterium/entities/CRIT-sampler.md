# CRIT-sampler Sampler

Revision: 1

## Definition

A Sampler exposes the observations accumulated during application activity.
`samples-map` reads the current sample entry and `reset-samples!` clears the
sampling state.

## Boundary

The contract does not schedule activity or require a particular sample
representation. Its sample entry is not the complete benchmark data map.

## Identity rationale

Code that reads and resets observations can work with both function wrappers
and event triggers.

## Kind labels

- contract

## Source locators

- `bases/criterium/src/criterium/sampler.clj`: `Sampler`, `samples-map`, `reset-samples!`

## Relationships

### returns CRIT-samples

Instrumented functions and triggers expose individual observations through
`samples-map`.

### returns CRIT-digest

Sampled functions expose compressed distributions instead.
