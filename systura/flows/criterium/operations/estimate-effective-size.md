# estimate-effective-size Estimate effective size

Revision: 1

## Purpose

Find how much information the samples contain.

## Entity

CRIT-analysis

## Consumes

- metric-samples
- sufficient-samples
- sample-outliers

## Effects

- writes: standard output

## Outcomes

- estimated: effective-sample-size
- not-estimated: effective-size-unavailable

## Notes

Without the outliers, the samples can be insufficient.
