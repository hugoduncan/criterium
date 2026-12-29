# present-allocations Present allocations

Revision: 1

## Purpose

Show the allocations to the user.

## Entity

CRIT-views

## Consumes

- allocation-trace
- report-plan

## Effects

- writes: viewer

## Outcomes

- presented: allocation-report
- failed: benchmark-exception

## Notes

An unknown viewer fails here, after all measurements.
