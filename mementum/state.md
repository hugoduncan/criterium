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

## Pull request 165

[Pull request 165](https://github.com/hugoduncan/criterium/pull/165) is merged. It contains tasks 006 to 009, and was squash-merged into `develop` as `4a912baf` on 2026-12-30, with all CI jobs passing on `ff43b5bd`. Local `wip` was then reset to `origin/develop` at the user's request. The commits of tasks 006 to 009 that these records name are in the history of the pull request, not of `develop`.

## Pull request 166

[Pull request 166](https://github.com/hugoduncan/criterium/pull/166) is merged. It contains task 010, and was squash-merged into `develop` as `7a188bf5` on 2027-01-01, with all CI jobs passing on `3aabea89`. The trees of `develop` and `wip` were then equal. Local `wip` was then reset to `origin/develop` at the user's request.

## Known defects without a task

- These functions state that they accept a `LongArray` or any typed array, but throw `ClassCastException` for a `LongArray`. Real quantitative samples are a `DoubleArray`.
  - `criterium.stats.core`: `mean`, `sum` and `sum-of-squares`.
  - `criterium.stats.kde`: `isj-bandwidth`, `count-modes`, `critical-bandwidth`, `locate-modes`, `silverman-bootstrap-sample`, `silverman-test` and `acr-test`. `critical-bandwidths` also throws, but does not name the array types.
  - `criterium.stats.knuth/optimal-bins`, without `:min` and `:max`.
- `criterium.measured-test/opaque-behaviour-test` failed one time in CI, on `d893f342` (Ubuntu, no agent, compiler blackhole step): the check needs more than 0.176 and measured 0.146. The later runs passed. The cause was not examined.
- `bb code-lint` reports 3 errors and 19 warnings on `develop` with clj-kondo 2026.12.07, and none with the pinned 2026.04.15. Use the pinned version for local checks. An update of the pin must first correct these findings.

## Current work

Task [012 — R installation and KDE of a LongArray](../munera/closed/012-r-install-and-kde-long-array/scope.md) is closed at the user's request, with no separate implementation review. The R package steps of `tests.yml` use `scripts/install-r-packages.R`, which stops with the names of the packages that do not load. `kde/kde` accepts a `LongArray`. [Pull request 168](https://github.com/hugoduncan/criterium/pull/168) contains the task, and its CI passed on `4fd428bb`, before the commit that closed the task.

To run Linux workflow steps locally, use [`bb act`](https://github.com/hugoduncan/bb-task-lib#local-github-actions) with a Podman machine. It refuses a linked worktree such as this one, thus use a temporary clone. The pinned `bb-task-lib` of this project does not contain `act`; `f216964e` does.

Task [011 — Statistics of the density estimate](../munera/closed/011-kde-stats-mass/scope.md) is closed at the user's request, with no separate implementation review. The KDE result records the exact mean and variance of the full density, and `:kde-stats` reads them, as the user [chose](../munera/closed/011-kde-stats-mass/requirements-questions.md). Before, it integrated over the grid, which can cut the density, and the mean of the `histogram` plan could be much too low. The [design](../munera/closed/011-kde-stats-mass/design.md) tells why the integral was there. The changed R comparison passed in CI, and [pull request 167](https://github.com/hugoduncan/criterium/pull/167) is merged as `ce14a817`.

Task [010 — Test gaps](../munera/closed/010-test-gaps/scope.md) is closed at the user's request. The `:validation` suite runs the KDE statistics test again, with the R comparisons in CI, and the `metrics-samples` helper gives the array types of collection. CI also needed `r-base-dev` and no background maintenance of git in `run_staged_test.clj`. No separate implementation review and no knowledge extraction were run.

Task [009 — Reliable checks](../munera/closed/009-reliable-checks/scope.md) is closed at the user's request, without a separate implementation review. It corrected the digest `compressed?` check (`8004b0c7`), the instrumentation state after `with-clean-instrumentation` (`d4e41beb`) and the lower limit of `sampled-fn-test` (`55e763c1`). See the [evidence](../munera/closed/009-reliable-checks/implementation.md). CI and the native-agent and R validation suites were not run.

Task [008 — Digest outlier counts, filtering and printing](../munera/closed/008-digest-outliers/scope.md) is closed at the user's request. Its [implementation review](../munera/closed/008-digest-outliers/implementation.md#implementation-review) is complete at `d7dd97c2` with no held findings. Knowledge extraction is complete in `e747ee62` to `afcd8f5b`. Decision extraction found no Systura Decisions model (`systura/decisions/` does not exist), so it recorded nothing. The [validation policy](../design/validation.md) holds the one new project-wide decision. Until a model exists, the `extract-task-decisions` stage has the same result for each task. The `:slow` and R validation suites and CI were not run. For a release note, the squash merge needs a `fix:` subject.

Task [007 — Analysis graph](../munera/closed/007-analysis-graph/scope.md) is closed at the user's request. `criterium.analysis-graph/dot` exports the provenance records of a retained result as DOT text, and `graph` returns the model. See the [design](../munera/closed/007-analysis-graph/design.md) and the [evidence](../munera/closed/007-analysis-graph/implementation.md). The user accepted one [limit](../munera/closed/007-analysis-graph/design.md#data-and-failures): maps as entry IDs or path elements, and Java sorted maps in option values, can stop the export. Knowledge extraction is complete in `e0a50cbf` to `5fb026d6`.

Task [006 — Analysis provenance](../munera/closed/006-analysis-provenance/scope.md) is closed at the user's request. All review corrections are verified and no finding is held. Knowledge extraction is complete in `7a966b84` and `84519050`. Decision extraction was not run, because no Decisions model exists. The `:slow`, native-agent and R validation suites and CI were not run on the final code.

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
