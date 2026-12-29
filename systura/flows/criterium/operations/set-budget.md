# set-budget Set budget

Revision: 1

## Purpose

Keep the benchmark in the time limit.

## Entity

CRIT-collection

## Consumes

- measured-input-time
- sampling-plan

## Effects

- writes: standard output

## Outcomes

- full: sample-budget
- limited: sample-budget, time-limit-notice

## Notes

Also subtracts the time that `estimate-time` used from the time limit.
