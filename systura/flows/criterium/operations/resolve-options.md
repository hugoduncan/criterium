# resolve-options Resolve options

Revision: 1

## Purpose

Resolve the benchmark plan before measurement. Reject unknown options, metrics
and collection plans.

## Entity

CRIT-bench

## Consumes

- bench-options

## Effects

- reads: default viewer

## Outcomes

- resolved: sampling-plan, report-plan
- refused: option-problem
