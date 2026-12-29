# adjust-intervals Adjust intervals

Revision: 1

## Purpose

Correct the intervals for samples that are not independent.

## Entity

CRIT-analysis

## Consumes

- time-statistics
- effective-sample-size

## Outcomes

- adjusted: adjusted-statistics

## Notes

The function `bootstrap-stats` does this after `estimate-statistics`. If the correction is not necessary, the code does not add adjusted intervals. No viewer reads them.
