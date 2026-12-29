# warm-up Warm up

Revision: 1

## Purpose

Let the JVM compile the code before measurement.

## Entity

CRIT-collection

## Consumes

- measured-expression
- sampling-plan
- sample-budget

## Effects

- writes: JIT compiler
- writes: garbage collector

## Outcomes

- warmed: warmed-code, warmup-input-time
- failed: benchmark-exception

## Notes

Uses the warmup inputs.
