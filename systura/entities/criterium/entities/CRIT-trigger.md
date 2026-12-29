# CRIT-trigger Interval trigger

Revision: 1

## Definition

The first firing records a timestamp. Each later firing records the elapsed
time since the previous firing and establishes the next start time.

## Boundary

The interval can span unrelated work. A trigger neither invokes a benchmark
subject nor attributes the interval to one function.

## Identity rationale

An event interval has two boundaries that the application chooses. A function
wrapper cannot generally observe both.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/trigger.clj`: `trigger`, `fire!`
- `bases/criterium/src/criterium/trigger/impl.clj`: `Trigger`, `fire!`, `samples->samples-map`

## Relationships

### provides CRIT-sampler

Reading exposes intervals as elapsed time samples. Reset clears the samples
and the reference timestamp.
