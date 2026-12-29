# present-modes Present modes

Revision: 1

## Purpose

Warn the user if the code has more than one typical time.

## Entity

CRIT-views

## Consumes

- mode-check
- report-plan

## Effects

- writes: viewer

## Outcomes

- warned: mode-warning
- silent: no-mode-warning
- failed: benchmark-exception

## Notes

An unknown viewer fails here, after all measurements.
