# CRIT-agent Native tracing agent

Revision: 1

## Definition

The native agent exposes JVM events during a tracing scope. The Clojure API
pairs allocation records or a call tree with the result of executing the
supplied code.

## Boundary

If the agent is unavailable, the scope can still evaluate the code and return
nil for the trace. The agent does not supply benchmark statistics.

## Identity rationale

Allocation and call tracing depend on the same optional JVM capability. Timing
a subject does not require it.

## Kind labels

- contract

## Source locators

- `bases/agent/src/clj/criterium/agent.clj`: `with-allocation-tracing`, `with-call-tracing`
