# trace-allocations Trace allocations

Revision: 1

## Purpose

Find what the code allocates, without an effect on the samples.

## Consumes

- measured-expression
- trace-instruction
- metric-samples

## Effects

- reads: native agent
- writes: native agent

## Outcomes

- traced: allocation-trace
- not-traced: trace-unavailable
- failed: benchmark-exception
