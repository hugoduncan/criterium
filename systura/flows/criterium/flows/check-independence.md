# check-independence Check independence

Revision: 1

## Purpose

Tell the user if the samples depend on each other.

## Inputs

- bench-options
- measured-expression

## Results

- warned, goal: pattern-warning
- passed, goal: no-pattern-warning
- not-checked: insufficient-samples
- refused: option-problem
- failed: benchmark-exception
