# resolve-options Resolve options

Revision: 1

## Purpose

Refuse unknown options, metrics and collect plans, and get a full plan before anything runs.

## Consumes

- bench-options

## Effects

- reads: default viewer

## Outcomes

- resolved: sampling-plan, report-plan
- refused: option-problem
