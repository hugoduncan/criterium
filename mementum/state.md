# Working state

## Entity model

The [Systura entity model](../systura/entities/criterium/model.md) (`CRIT`) describes Criterium 0.5.x at `76a1e18e`. It covers controlled benchmarks, application sampling, analysis, views, domains and tracing. Use `python3 .psi/skills/systura/scripts/systura.py entities graph CRIT` to inspect the relationships. The Markdown definitions govern the model. The TSV indexes derive from them.

## Flow model

The [Systura flow model](../systura/flows/criterium/model.md) describes how `bench` derives its reports. This copy is authoritative. The copy in the experiments of the Systura repository is its origin, and is now out of date. The model was checked against the code at `32cde18`. The flow model uses `CRIT` IDs for shared types and operations. Run `python3 .psi/skills/systura/scripts/systura.py flows check criterium` to check the flows. Check the `CRIT` IDs separately against the entity model. Two findings are expected: `time-limit-notice` is used by no flow, and `adjust-intervals` is in no flow.

The check of the model found these problems in the code. They are not corrected, and no task exists for them:

- If the warmup inputs cost more than the measured inputs, the run exceeds `:limit-time-s` with no notice (16.7 s for a limit of 2 s).
- The code calculates intervals that include autocorrelation, but no viewer shows them.
- The collect plan `:without-jit-warmup` calls itself and overflows the stack.
- The report does not state that a requested allocation trace or the mode check was not done.
- An unknown `:viewer` fails only after all measurements.

## Known defects without a task

- `compressed?` in `components/stats/src/criterium/stats/t_digest/merging_digest.clj` calls `empty`, not `empty?`, so it is always truthy. The check in `transform` cannot fail, and `transform` of an uncompressed digest silently drops the buffered points (verified: 3 points gave a sample count of 0). `sampler/samples-map` compresses each digest first, so sampled-function analysis is not affected.
- The `:slow` test `criterium.sampled-fn-test/sampled-fn-test` fails intermittently on Darwin arm64. It requires a median of more than 10000 ns for a 10000 ns wait, but the median is often exactly 10000.0. The clock step is about 41.7 ns, and 240 steps are 10000 ns. It failed in 4 of 5 runs at `d893f342`, before tasks 006 and 008. The lower limit must include 10000.
- `with-clean-instrumentation` leaves Malli instrumentation off for the tests that run later. See the [memory](memories/kaocha-instrumentation-can-be-off.md).

## Current work

Task [008 — Digest outlier counts, filtering and printing](../munera/closed/008-digest-outliers/scope.md) is closed at the user's request. Its [implementation review](../munera/closed/008-digest-outliers/implementation.md#implementation-review) is complete at `d7dd97c2` with no held findings. Knowledge extraction is complete in `e747ee62` to `afcd8f5b`. Decision extraction found no Systura Decisions model (`systura/decisions/` does not exist), so it recorded nothing. The [validation policy](../design/validation.md) holds the one new project-wide decision. Until a model exists, the `extract-task-decisions` stage has the same result for each task. The `:slow` and R validation suites and CI were not run. For a release note, the squash merge needs a `fix:` subject.

Task [007 — Analysis graph](../munera/open/007-analysis-graph/scope.md) has [requirements](../munera/open/007-analysis-graph/requirements.md) ready for review. Task 008 no longer blocks it. The user chose detailed labels by default, a shorter differences view, and optional result summaries. Both views show when the requested and effective settings differ. See [display decisions](../munera/open/007-analysis-graph/task-decisions.md).

Task [006 — Analysis provenance](../munera/closed/006-analysis-provenance/scope.md) is closed at the user's request. All review corrections are verified and no finding is held. Knowledge extraction is complete in `7a966b84` and `84519050`. Decision extraction was not run, because no Decisions model exists. The `:slow`, native-agent and R validation suites and CI were not run on the final code. The user approved the next steps: correct the three known defects in one maintenance task with a commit for each, then resume 007.

Task [005 — Adopt the shared project tooling setup](../munera/closed/005-adopt-project-tooling-setup/design.md) is closed at the user's request. All 14 slices are done, and the final reviews found no remaining actionable issues. Knowledge extraction completed in `bbbd117` and `9b0d3da`.

Work that remains after the closure of task 005:

- **CI on the final code:** the last CI run of draft PR [162](https://github.com/hugoduncan/criterium/pull/162) passed on `81083f2`. `build.checks` and its tests changed after that, and the commits are not pushed. Push `wip`, which needs the authority of the user, and make sure that all jobs pass before the merge.
- **Release workflow:** the changed `release.yml` has not run. The review of its diff is the only evidence.
- **Hooks:** they are not installed in the real repository. The maintainer runs `bb install-hooks`, which affects all worktrees.
- **Branch protection:** if `develop` names required checks, the maintainer must add "Lint, format and links". This was not examined.

The call-tracing tests with the agent are intermittent in CI ("wrapper tree not found in call traces", `agent.clj:422`). `develop` has the same failure; run the failed job again.

Design hazard to remember: a git hook must not start Babashka with `GIT_DIR` and `GIT_INDEX_FILE` set. If Babashka then gets a git dependency, the checkout replaces the index of the project.

PR [161](https://github.com/hugoduncan/criterium/pull/161) is merged. It was squash-merged into `develop` as `df35c26` on 2026-10-26, with all CI checks passing, and released in `v0.5.253-ALPHA`. `develop` is the default branch; `master` stays at the 0.4.6 release (2020) and does not contain the 0.5 work.

CI preflight must include the tests, the three check tasks (`bb code-lint`, `bb code-format check` and `bb link-lint`) and `clojure -M:dev:test:check-warnings`. CI runs `check-warnings` only in the Ubuntu non-agent job. CI installs the tool versions that `tool-versions.txt` states.

Task [004 — Array argument hints and opaque reference reads](../munera/closed/004-array-argument-hints/design.md) is complete and closed at the user's request. All implementation and review follow-up steps are complete. Final implementation, test, documentation, and code-shape reviews found no remaining actionable issues.

Arrays now use exact JVM-name string hints and opaque reference cells. Tests cover metadata, routing, structure, identity, contents, compiler behaviour, public APIs, and generated arguments. The final focused measured, array, and arg-gen suites passed with both original and reversed array-case order: 51 tests and 1878 assertions in each run. Original order was restored.

Knowledge extraction completed in `2d2e834` and `02e5593`. The input-barrier knowledge now describes array reference transport; the type-capture memory records the mixed-input expression-factoring lesson. No knowledge update remains pending for task 004.

No tests were rerun for closure. See the task's implementation notes for the acceptance evidence and review results. See the [Munera board](../munera/board.md) for scheduled work.

## Relevant knowledge

- [Input barrier](knowledge/jit-anti-hoisting-input-barrier.md): cell routing, exact array metadata, setup escape, opaque reads, and measurement limits. Arrays use `AtomicReference` without array copies or element boxing.
- [Type capture routing](memories/capture-arg-types-only-widens-long-double.md): verify captured metadata and cell routing directly; expression factoring can change which inputs a test exercises.

## Validation limits

Fresh runtime and compiler-mode checks passed on Clojure 1.11.4 and 1.12.4. Compiler timing oracles are unsupported on Darwin arm64; native-agent allocation checks were not run. Dynamic `make-array` locals can infer `Object`; broader inference changes remain outside task 004's scope.
