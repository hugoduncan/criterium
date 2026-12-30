# Steps

- [x] Statistics readers can trace transformed samples, quantiles, outliers, histograms, tail and correlation results.
- [x] Statistics readers can repeat bootstrap, density, mode and distribution analyses.
- [x] Trace and domain users can inspect the inputs of derived entries.
- [x] Benchmark users can verify an example. Review and check the complete change.

## Implementation review corrections

Authorised corrections from the review of `f0b6fd66`. A checked item is
verified. `RTI` is `review-task-implementation`, `TTR` is `task-test-review`,
`TS` is `test-shaper`, `RTD` is `review-task-docs` and `CS` is `code-shaper`.

- [x] A1 (Material; RTI-1, TTR-002, TS-4, RTD-1, CS-1). Record only the inputs that a histogram used.
- [x] A2 (Material; TTR-001, TS-1, part of RTI-4). Test the operation name and supplied options.
- [x] A3 (Material; TTR-004, TS-2, part of RTI-4). Test outlier significance, regression and log-log records.
- [x] A4 (Material; TTR-003, TS-3, TS-9). Test modes replay on data that has a mode, and show that the seed has an effect.
- [x] A5 (Advisory; RTI-2, TTR-006, TS-7, RTD-2, CS-3). Omit the tail quantile when a threshold is supplied.
- [x] A6 (Advisory; RTI-3, TTR-008, CS-4, part of TS-5). Record box-plot sources of comparisons without an axis.
- [x] A7 (Advisory; TS-6). Check the complete domain fallback paths.
- [x] A8 (Advisory; TTR-005, part of TS-5). Test the histogram and treemap options.
- [x] A9 (Advisory; CS-2). Use one resolved default for the calculation and the record.
- [x] A10 (Advisory; TTR-007). Test the bootstrap `:ess` input.
- [x] A11 (Advisory; RTI-5, RTD-3, CS-5). Document `:seed` in five docstrings.
- [x] A12 (Advisory; RTD-4). Describe the shape of `:by-run` in the README.
- [x] A13 (Advisory; TS-8). Label the four behaviours in `actual-inputs-test`.
- [x] M1 (Mechanical; RTI-6, CS-6). Delete `criterium.util.bootstrap/bootstrap-stats*`.
- [x] M2 (Mechanical; CS-7). Remove the redundant outlier ID guards in `kde` and `modes`.
- [x] M3 (Mechanical; CS-8). Use one default idiom in `modes-for-metric`.
- [x] M4 (Mechanical; RTI-7, CS-9). Wrap the listed lines that are longer than 80 characters.
- [ ] HELD TS-10 (Mechanical). Loop assertions in
  `bases/criterium/test/criterium/analyse/provenance_test.clj` do not name the
  analysis that failed. The `doseq` forms over entry IDs are in
  `correlation-and-tail-test` (two), `seeded-plan-test`, `nested-trace-test`,
  `call-tree-test`, `domain-test` (three) and `domain-fits-test`. The proposed
  correction adds a `testing` context or an `is` message that contains the ID.
  The review assessment did not authorise or reject this finding. Action: a
  person must authorise or reject it.
