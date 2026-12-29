# trace-allocations Trace allocations

Revision: 2

## Purpose

Find what the code allocates, without an effect on the samples.

## Entity

CRIT-benchmark

## Consumes

- measured-expression
- trace-instruction
- metric-samples

## Effects

- reads: native tracing agent
- writes: native tracing agent

## Outcomes

- traced: allocation-trace
- not-traced: trace-unavailable
- failed: benchmark-exception
