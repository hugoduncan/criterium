# present-pattern Present pattern

Revision: 1

## Purpose

Show the user the dependence between samples, unless all metrics passed.

## Entity

CRIT-views

## Consumes

- sampling-pattern
- report-plan

## Effects

- writes: viewer

## Outcomes

- warned: pattern-warning
- silent: no-pattern-warning
- failed: benchmark-exception

## Notes

An unknown viewer fails here, after all measurements.
