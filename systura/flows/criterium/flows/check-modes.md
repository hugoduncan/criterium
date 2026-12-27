# check-modes Check modes

Revision: 1

## Purpose

Warn the user if one typical time does not describe the code.

## Inputs

- bench-options
- measured-expression

## Results

- warned, goal: mode-warning
- one-mode, goal: no-mode-warning
- not-checked: mode-check-unavailable
- refused: option-problem
- failed: benchmark-exception
