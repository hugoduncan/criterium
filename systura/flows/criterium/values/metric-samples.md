# metric-samples Metric samples

Revision: 1

## Meaning

The measurements of each batch, in the order of collection.

## Known facts

- Garbage collection was forced before the first sample
- All samples have the same batch size
- It is not known that a batch took the target time

## Type

Collected metrics map

## Cardinality

2..n sample

## Depth

1..n

## Realised

Unknown

## About

- measured-expression

## Notes

The measurements are realised. The samples also hold the value of the expression, which can be lazy.
