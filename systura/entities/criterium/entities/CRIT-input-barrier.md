# CRIT-input-barrier Opaque input barrier

Revision: 1

## Definition

The barrier stores each eligible argument in an atomic cell before timing.
Each evaluation reads the cell with `getOpaque` so the compiler cannot assume
a constant input across the batch.

## Boundary

Primitive types select suitable cells and conversions. An array travels by
reference with its exact JVM type hint. The barrier neither copies the array
nor prevents the subject from modifying it.

## Identity rationale

Input stability and unused results pose different optimisation risks.
Protecting one does not protect the other.

## Kind labels

- operation

## Source locators

- `bases/criterium/src/criterium/measured/impl.clj`: `cell-kind`, `opaque-cell`, `arg-bindings`

## Relationships

### uses CRIT-blackhole

Publishing the cell before timing prevents the compiler from treating it as
local to the measuring thread.
