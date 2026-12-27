# trace-instruction Trace instruction

Revision: 1

## Meaning

The user told Criterium to trace allocations.

## Known facts

- None

## Type

Boolean

## Cardinality

1

## Depth

0

## Realised

Yes

## Notes

The user gives it as the option `:with-allocation-trace` of `bench`. It is a separate value because only one flow needs it.
