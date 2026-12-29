# CRIT-allocation-trace Allocation trace

Revision: 1

## Definition

An allocation trace groups allocation records with the initiating thread ID,
evaluation count and elapsed time of the tracing scope. In a benchmark the
records come from a separate invocation after collection.

## Boundary

Records can include other threads. The trace is not the thread allocation
metric from timed batches. If no trace is available, the benchmark omits the
entry.

## Identity rationale

Allocation sites and object types support questions that a count of allocated
bytes alone cannot answer.

## Kind labels

- data

## Source locators

- `bases/criterium/src/criterium/allocation.clj`: `with-allocation-trace`, `filter-thread`
- `bases/criterium/src/criterium/bench.clj`: `collect-allocation-trace`

## Relationships

### part-of CRIT-data-map evidence

The benchmark stores an available trace at `[:samples :allocation-trace]` when
requested.

### uses CRIT-agent

The native tracing scope supplies the records. The wrapper adds context for
filtering and analysis.
