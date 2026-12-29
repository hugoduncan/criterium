# present-effective-size Present effective size

Revision: 1

## Purpose

Show the user how much the dependence between samples reduces the information.

## Entity

CRIT-views

## Consumes

- effective-sample-size
- report-plan

## Effects

- writes: viewer

## Outcomes

- presented: effective-size-report
- silent: no-effective-size-report
- failed: benchmark-exception

## Notes

An unknown viewer fails here, after all measurements.
