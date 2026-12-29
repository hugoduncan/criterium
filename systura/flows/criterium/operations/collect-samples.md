# collect-samples Collect samples

Revision: 1

## Purpose

Measure batches that are long enough for the clock.

## Entity

CRIT-collection

## Consumes

- measured-expression
- sampling-plan
- sample-budget
- warmed-code
- warmup-input-time

## Effects

- writes: garbage collector

## Outcomes

- collected: metric-samples, expression-value
- failed: benchmark-exception

## Notes

Uses the measured inputs, but selects the batch size from the time for the warmup inputs. The calculation discards the fraction of a nanosecond.
