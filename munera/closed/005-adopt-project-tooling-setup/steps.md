# 005 — Steps

The plan is in [plan.md](plan.md). "Concept" refers to [design.md](design.md).
Do the slices in order. Commit after each slice. At the end of each slice, the
default test suite and each check task that exists must pass.

## Slice 1 — Version statement, file sets and tool gate

Needs: nothing. Result: tested functions that the later tasks use.

- [x] 1.1 Add `tool-versions.txt` with the four lines of concept 2. Set
  `:min-bb-version` in `bb.edn` to the stated Babashka version. Add the four
  lines to `.claude/CLAUDE.md`.
  Done when: the three files have equal versions.
- [x] 1.2 Add `babashka/process` to `build/deps.edn` (plan, "Plan choices").
  Done when: `clojure -M:kaocha:dev:test` loads `babashka.process` with Java 11
  or the local JVM, and the existing tests pass.
- [x] 1.3 Add `build.checks` with the file sets of concept 1 and their failures
  ("Failure semantics", "File set" rows). Add the tests in `checks_test.clj`.
  Constraint: only `babashka.fs`, `babashka.process` and Clojure namespaces
  (concept 10). Tests set a git identity in each temporary repository.
  Done when: the file-set cases of plan, "Verification", pass.
- [x] 1.4 Add the version statement reader, the reading of tool output, the
  comparison and the tool gate of concept 2. Add their tests, with text as
  input.
  Done when: the comparison and tool-output cases of plan, "Verification",
  pass, and each "Tool gate" row of "Failure semantics" has a test or a
  recorded manual check.
- [x] 1.5 Add the test that compares the copies in `bb.edn` and
  `.claude/CLAUDE.md` with `tool-versions.txt`.
  Done when: the test passes, and fails after a temporary change to one copy.
- [x] 1.6 Add `build/src` to `:paths` of `bb.edn`.
  Done when: `bb -e "(require 'build.checks)"` succeeds, and `bb tasks` lists
  the existing tasks.

## Slice 2 — Lint

Needs: slice 1. Result: `bb code-lint` passes on the source set.

- [x] 2.1 Change `.clj-kondo/config.edn` as concept 4 states: `:auto-load-configs
  false`, the 7 import directories of plan, "Plan choices", in `:config-paths`
  before the two export directories, no `:output :exclude-files`.
- [x] 2.2 Change `.gitignore`: ignore `.clj-kondo/imports/org.hugoduncan/` in
  place of `.clj-kondo/imports/`, and add `.psi/metrics.edn`. Run the imports
  command of plan, "Plan choices", which deletes `.clj-kondo/imports` first.
  Add the 7 third-party directories to git.
  Done when: `git ls-files .clj-kondo/imports` shows exactly the 7 directories
  of plan, "Plan choices", no `org.hugoduncan` import and no cache;
  `git status` shows no own exports.
- [x] 2.3 Add the lint call to `build.checks` and the `code-lint` task to
  `bb.edn` (concept 3; plan, "Lint call"). Remove the `lint` task.
  Done when: `bb code-lint` reports the 15 known warnings and no other; with an
  argument it fails with the usage; the output is the same as with automatic
  loading of the committed imports (plan, "Import directories").
- [x] 2.4 Correct the 5 findings in tests and `dev` in the code. Add the 10
  inline ignores for `:protocol-method-arity-mismatch` (concept 9).
  Constraint: no arity, type hint or arithmetic changes; each ignore is on the
  smallest form that clj-kondo accepts, for that linter only.
  Done when: `bb code-lint` exits with 0; the default test suite and
  `clojure -M:dev:test:check-warnings` pass.

## Slice 3 — Format

Needs: slice 1. Result: `bb code-format check` passes on the source set.

- [x] 3.1 Add `bb-task-lib` to `:deps` of `bb.edn` (plan, "`bb-task-lib`
  coordinate"). Add the `code-format` task: the tool gate, then the library
  `cljfmt` task with the source set as default paths. Remove the `fmt` task
  and the `:cljfmt` alias of `deps.edn`.
  Done when: `bb code-format` and `bb code-format check` report the 4 known
  files and change no file.
- [x] 3.2 Run `bb code-format fix`. Review the diff.
  Constraint: changes of white space only; `.clj-kondo/imports` does not
  change.
  Done when: `bb code-format check` and `bb code-lint` exit with 0, and the
  default test suite passes.

## Slice 4 — Links and outdated

Needs: slice 3 (the library entry). Result: `bb link-lint` passes;
`bb outdated` exists.

- [x] 4.1 Add the `link-lint` task: the tool gate, then the library `lychee`
  task with the document set as default paths.
  Done when: `bb link-lint` reports only the `README.md` link, and
  `bb link-lint <one path>` reports only that path.
- [x] 4.2 Correct `README.md`: "the array fix in 0.5.253-ALPHA", plain text
  (concept 9; R7).
  Done when: `bb link-lint` exits with 0.
- [x] 4.3 Add the `outdated` task from the library with its default antq
  version. Remove the `:outdated` alias of `deps.edn`.
  Done when: `bb outdated` gives a report, and `bb outdated --help` or
  `--upgrade` reaches antq.

## Slice 5 — Staged run

Needs: nothing from slices 2–4. Result: a tested program for the gates.

- [x] 5.1 Add `scripts/run-staged.sh`, executable, with the five steps of
  concept 5 in that order.
  Constraints: POSIX shell; the index is read before the directory changes;
  the variables of `git rev-parse --local-env-vars` are removed before the
  command starts; the failures are those of "Failure semantics", "Staged run"
  rows, with the deletion exception.
- [x] 5.2 Add `run_staged_test.clj` (concept 10). The command under test is a
  git or shell command.
  Done when: tests pass for staged content, untracked files, intent-to-add
  entries, the removed variables, the exit status, no command, and an
  unchanged index and work tree. The default suite passes.

## Slice 6 — Hooks

Needs: slices 2–5. Result: the commit gates replace the old hooks.

- [x] 6.1 Add `.pre-commit-config.yaml` with the three hooks (concept 6; plan,
  "Hook entries").
- [x] 6.2 Add the `install-hooks` task to `bb.edn`.
- [x] 6.3 Remove `.githooks/` and `scripts/install-hooks.sh`.
  Done when: in a temporary clone with the hooks installed, a commit with no
  finding succeeds and a commit with a lint defect stops. `bb line-length` has
  the same definition as before.

## Slice 7 — Instructions

Needs: slices 1–6. Result: `.claude/CLAUDE.md` agrees with the repository.

- [x] 7.1 Replace the "Code Quality" commands of `.claude/CLAUDE.md` with the
  content that R18 states: the four tasks, the imports command, the hook
  installation, the change from a set `core.hooksPath` (concept 6), the
  version lines, the other necessary tools (git, `pre-commit`, Java, the
  Clojure CLI), and the note on `bb outdated --upgrade`.
  Done when: each command in the section runs, and the three checks and the
  version copy test pass.
- [x] 7.2 Search the tracked files, apart from `munera`, `mementum` and
  `CHANGELOG.md`, for `bb lint`, `bb fmt`, `:cljfmt`, `:outdated`, `.githooks`
  and `install-hooks.sh`. Remove each reference.
  Done when: the search finds nothing.

## Slice 8 — CI

Needs: slices 1–4. Result: the workflows use the tasks and the stated
versions. See plan, "CI installation".

- [x] 8.1 Add the checks job to `tests.yml`. The format step and the link
  step run also after a failed step (plan, "Checks job").
- [x] 8.2 Change the matrix jobs: version step, Babashka with the stated
  version, no clj-kondo installation, generation or lint step.
  Constraint: no other step changes (R16).
- [x] 8.3 Change "Test and Lint" of `release.yml`: the stated Babashka and
  clj-kondo, and `bb code-lint` in place of the generation and lint steps.
  Done when: a review of the workflow diff finds no version literal for the
  four tools, no removed check and no path list. This slice has no push and
  no CI run. The first CI run of the changed `tests.yml` is step 9.10. No
  step runs `release.yml`; this review is its only evidence.

## Slice 9 — Acceptance

Needs: slices 1–8. Record the commands and the results of each step in
`implementation.md`. Remove each temporary defect.

- [x] 9.1 Criteria 1 and 2: a lint and a format defect in each area, a broken
  link and a broken anchor in each document area, and a defect in a new
  component directory. Each task fails and names the file.
- [x] 9.2 Criterion 3: for each check tool, absent from `PATH`, older and
  newer.
- [x] 9.3 Criterion 4: one path for `link-lint`; `check` changes nothing; `fix`
  corrects a defect and leaves `.clj-kondo/imports`.
- [x] 9.4 Criteria 5 and 7: in a new clone with no clj-kondo cache, the three
  checks pass. Run the imports command again; `git status` shows no change
  and no own exports.
  `git check-ignore` accepts `.psi/metrics.edn` and `.psi/project.local.edn`.
- [x] 9.5 Criterion 6: the default test suite and
  `clojure -M:dev:test:check-warnings` pass. Review the diff of the corrections
  in `src` from the start of the task.
- [x] 9.6 Criterion 8: each case, in a temporary clone with the hooks
  installed. Compare the index and the unstaged changes before and after.
- [x] 9.7 Criterion 9: in a temporary bare clone with two worktrees, the
  install command; a commit on a branch with no configuration; the change
  from a set `core.hooksPath`; the gates with the network off.
- [x] 9.8 Criterion 11: on one revision, compare the dependency files that
  `bb outdated` reports with those of the old alias. Show the antq version in
  the pinned library.
- [x] 9.9 Criterion 12: the search of step 7.2, and each command of the code
  quality instructions.
- [x] 9.10 Criterion 10, in three parts.
  - A CI run of `tests.yml` on the final revision, from a pull request. The
    checks job and the jobs that passed before this task pass.
  - One CI run of `tests.yml` with three defects together: one for lint, one
    for format and one broken link, on a branch that is not merged, from a
    second pull request. The three check steps each run and fail, each names
    its defect, and the checks job fails.
  - A review of the diff of `tests.yml` and `release.yml` from the start of
    the task, with the conditions of step 8.3.

  The run on the final revision is the first CI run of the changed
  `tests.yml` (plan, "CI installation"). No part runs `release.yml`. The two
  runs need a push. If there is no authority to push, record the obstacle
  and stop for the user.
  If a run fails because of a workflow: record the failure, correct the
  workflow in a new commit, record the correction, and run CI again. The
  final revision is the revision after the last correction. Do the review of
  the diff on that revision.
- [x] 9.11 Update `mementum/state.md` and the board entry with the result of
  step 9.10.

## Slice 10 — Implementation review follow-up

Needs: slices 1–9. R5: a default run examines its complete set, and a task
that cannot process a file in its set fails and names the file.

- [x] 10.1 `bb link-lint` passes and does not examine a tracked document that
  has a bracket pair in its name. `lychee` reads the name as a glob pattern.
  Trial: a broken link in a tracked `docs/[id].md` gives "[WARN] No files found
  for this input source" and exit status 0. The gate and CI use the same task,
  so they pass also. Correct "Defined domain" and "Failure semantics" in
  `design.md` first, then the code.
  Done when: the default run fails and names such a file, or finds its broken
  link, and an automated test covers the case.
- [x] 10.2 `bb link-lint` passes and does not examine a tracked document that
  is not valid UTF-8. Trial: a tracked document with the bytes `FF FE` before a
  broken link gives "[WARN] Skipping file with invalid UTF-8 content" and exit
  status 0. The "File that a tool cannot parse" row of `design.md`, "Failure
  semantics", is thus not true for `lychee`. Correct the row, then the code.
  Done when: the default run fails and names such a file, and an automated
  test covers the case.

## Slice 11 — CI evidence for the final revision

Needs: slice 10. Criterion 10 requires a CI run on the final revision.

- [x] 11.1 The run of step 9.10 was on `3ecab96`. Slice 10 then changed
  `bb.edn`, `build/src/build/checks.clj` and `checks_test.clj`, and
  `origin/wip` does not have these changes. Push `wip` to PR 162, and examine
  the run of `tests.yml`. If there is no authority to push, record the obstacle
  and stop for the user. Then update `mementum/state.md` and the board entry,
  which does not name slice 10.
  Done when: the checks job and the jobs that passed before this task pass on a
  revision that contains the last change of code or workflows, and
  `implementation.md` names the run and the revision.

## Slice 12 — Third implementation review follow-up

Needs: nothing. This is a correction of a record; no code changes.

- [x] 12.1 `mementum/state.md`, "CI preflight" paragraph, says that CI pins
  clj-kondo `2024.09.27` and that the local version reports two warnings that
  CI does not. Both are false after this task: CI installs the version in
  `tool-versions.txt`, and step 2.4 corrected the warnings. Replace the
  sentence with the three check tasks as part of the preflight.
  Done when: `git grep 2024.09.27 -- mementum` finds nothing, and
  `bb link-lint` exits with 0.

## Slice 13 — Test review follow-up

Needs: nothing. These steps change tests only.

- [x] 13.1 The two test files start git with the environment of the test run. If
  `GIT_DIR` is set, the tests write to that repository and not to the temporary
  one. `git rebase --exec` sets it in a linked worktree, which this project uses.
  Trial with `GIT_DIR` of a scratch repository: the tests added a commit
  ("first") to its branch, added test files to its index, and changed its
  `user.name`, `user.email` and `core.hooksPath`. Remove the variables that
  `git rev-parse --local-env-vars` lists from each process that the tests start,
  and from the git call of `build.checks` that a file-set test makes. If the
  second part needs a change of `build.checks`, do not add an option that only
  the tests use.
  Done when: with `GIT_DIR` and `GIT_INDEX_FILE` of a scratch repository set,
  the tests of both files pass, or stop before they write, and the commits,
  index and configuration of that repository do not change.
- [x] 13.2 No test covers a staged file with the skip-worktree bit, as in a
  sparse checkout. Git commits this file, so the staged tree must contain it
  (R11). Trial: without `--ignore-skip-worktree-bits` in `run-staged.sh`, all
  tests pass. Add a case to `staged-tree-test`.
  Done when: the case passes, and fails without that option.
- [x] 13.3 `stated-version-test`, `output-version-test` and `sufficient-test`
  call private functions of `build.checks`, and assert the internal map with
  `:number` and `:suffix`. A different internal structure with the same
  behaviour thus breaks them. Move their cases to `check-tool-test`, through
  `check-tool!` and the existing `gate-failure` helper. `version-copies-test`
  also calls `stated-version`; read the line in the test.
  Done when: `checks_test.clj` calls no private var of `build.checks`, and the
  comparison and tool-output cases of plan, "Verification", still have a test.

## Slice 14 — Third test review follow-up

Needs: nothing. These steps change tests only; the code is correct now.

- [x] 14.1 `failure-test` in `run_staged_test.clj` does not cover two conditions
  of `design.md`, "Failure semantics": the hook variables cannot be listed, and
  the new repository cannot be made. Trial: without the `fail` call for each
  condition in `run-staged.sh`, all tests pass, but the program runs the command
  and exits with 0. In the first condition, the command also gets the hook
  variables, which can damage the index of the project (concept 5). Add a case
  for each. A `git` shell script, first on the `PATH` of the program, can fail
  for one subcommand (`rev-parse` or `init`) and start the real git for the
  others.
  Done when: each case shows exit status 1, the message, no output of the
  command and no temporary directory that stays; and each case fails without
  its `fail` call.
- [x] 14.2 No test covers a tracked file with a merge conflict. Git lists it one
  time for each stage, and `tracked-paths` removes the copies. Trial: without
  `(distinct)` in `build.checks`, all tests pass, and a tool would get the same
  file three times. Add a case to `source-set-test`.
  Done when: the case shows the path one time, and fails without `(distinct)`.
