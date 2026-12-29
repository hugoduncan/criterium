# estimate-statistics Estimate statistics

Revision: 1

## Purpose

Estimate the time and its uncertainty.

## Entity

CRIT-analysis

## Consumes

- metric-samples
- sample-outliers

## Effects

- writes: standard output

## Outcomes

- estimated: time-statistics

## Notes

Prints a warning if there are fewer than 30 samples after the outliers are removed.
