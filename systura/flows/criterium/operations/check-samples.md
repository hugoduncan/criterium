# check-samples Check samples

Revision: 1

## Purpose

Find if the samples can show how they depend on each other.

## Entity

CRIT-analysis

## Consumes

- metric-samples

## Effects

- writes: standard output

## Outcomes

- sufficient: sufficient-samples
- insufficient: insufficient-samples

## Notes

The code does not have this function. Each calculation of autocorrelation makes the test.
