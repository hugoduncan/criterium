# Working state

## Current work

Task [005 — Adopt the shared project tooling setup](../munera/open/005-adopt-project-tooling-setup/scope.md) is open. Its scope, requirements and [design](../munera/open/005-adopt-project-tooling-setup/design.md) are written. The design has spike evidence for the three evidence obligations. The [plan](../munera/open/005-adopt-project-tooling-setup/plan.md) and [steps](../munera/open/005-adopt-project-tooling-setup/steps.md) have 9 slices. The plan ambiguity review added 2 follow-up items, and both are done: git gets the 7 import directories that the imports command generates after a deletion, and the first CI run of the changed `tests.yml` is step 9.10. The second plan review added 2 more items, and both are done: the format and link steps of the checks job run also after a failed step, so one defect run with three defects is sufficient; and no step runs `release.yml`, which starts only from `workflow_dispatch`, so the review of the workflow diff is its only evidence. The third plan review added no items. Slice 1 (version statement, file sets and tool gate in `build.checks`), slice 2 (`bb code-lint`, committed clj-kondo imports), slice 3 (`bb code-format`, `bb-task-lib` in `bb.edn`), slice 4 (`bb link-lint`, `bb outdated`), slice 5 (`scripts/run-staged.sh`, the staged run), slice 6 (`.pre-commit-config.yaml`, `bb install-hooks`), slice 7 (the instructions in `.claude/CLAUDE.md`) and slice 8 (the workflows) are done. The hooks are not installed in the real repository; the maintainer does this. Slice 9 (acceptance) is done: all criteria pass. Draft PR [162](https://github.com/hugoduncan/criterium/pull/162) has a CI run in which all jobs pass, and the closed PR 163 shows that each check fails for a defect. `release.yml` has not run. The implementation review added 2 items (slice 10), and both are done: `bb link-lint` fails for a document that `lychee` would not examine (a glob or URL name, or invalid UTF-8). The second implementation review added 1 item (slice 11), and it is done: all 7 jobs of CI run 52028411637 pass on `81083f2`. The third implementation review added 1 item (slice 12), a correction of this file, and it is done. The fourth added no items. The test review added 3 items (slice 13), and all are done: the tests and `build.checks` ignore the git variables of the caller, such as `GIT_DIR`. The third test review added 2 items (slice 14), and both are done: test cases for a git failure in the staged run and for a merge conflict in the source set. Slice 13 changed `build.checks` after the last CI run, so criterion 10 needs a push of `wip` to PR 162 and a new run. The fourth test review added no items. The next step is that push, which needs the authority of the user.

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
