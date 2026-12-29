# estimate-time Estimate time

Revision: 1

## Purpose

Get a first time, to select the batch size and the budget.

## Entity

CRIT-collection

## Consumes

- measured-expression
- sampling-plan

## Effects

- writes: garbage collector

## Outcomes

- estimated: measured-input-time
- failed: benchmark-exception
