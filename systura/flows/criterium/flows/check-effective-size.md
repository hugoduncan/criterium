# check-effective-size Check effective size

Revision: 1

## Purpose

Tell the user how much information the samples contain, if they depend on each other.

## Inputs

- bench-options
- measured-expression

## Results

- reported, goal: effective-size-report
- not-reduced, goal: no-effective-size-report
- not-checked: insufficient-samples
- not-estimated: effective-size-unavailable
- refused: option-problem
- failed: benchmark-exception
