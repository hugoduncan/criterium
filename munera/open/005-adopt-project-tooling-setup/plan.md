# 005 — Plan

This plan implements [design.md](design.md). It uses the terms and the concept
numbers of that file, and the requirement and criterion numbers of
[requirements.md](requirements.md). The checklist is in [steps.md](steps.md).

## Approach

- Each slice is one commit or more. After each slice, the default test suite
  passes, and each check task that exists passes.
- The order follows the suggested order of [task-decisions.md](task-decisions.md):
  tasks and findings, then imports, links and `outdated`, then hooks, then CI.
- A check task replaces the old task in the same slice. No slice has two
  definitions of a check.
- The design is stable. If a step finds a problem in it, correct `design.md`
  first, then this plan.
- `systura/` is untracked and is not part of this task. Do not commit it.

## Artifacts

| Artifact | Change | Slice |
|---|---|---|
| `tool-versions.txt` | New: the version statement | 1 |
| `build/src/build/checks.clj` | New: namespace `build.checks`, alias `checks` | 1, 2 |
| `build/test/build/checks_test.clj` | New: namespace `build.checks-test` | 1 |
| `build/deps.edn` | Add `babashka/process` | 1 |
| `bb.edn` | `:min-bb-version`, `:paths`, `:deps`; new tasks; remove `lint`, `fmt` | 1–4, 6 |
| `.clj-kondo/config.edn` | `:auto-load-configs`, `:config-paths`; remove `:output` | 2 |
| `.clj-kondo/imports/**` | Third-party imports enter git | 2 |
| `.gitignore` | Import rule, `.psi/metrics.edn` | 2 |
| Sources with findings | 15 lint corrections, 4 format corrections | 2, 3 |
| `deps.edn` | Remove `:cljfmt` and `:outdated` | 3, 4 |
| `README.md` | Array fix text, no link | 4 |
| `scripts/run-staged.sh` | New: the staged run | 5 |
| `build/test/build/run_staged_test.clj` | New: namespace `build.run-staged-test` | 5 |
| `.pre-commit-config.yaml` | New: three local hooks | 6 |
| `.githooks/`, `scripts/install-hooks.sh` | Removed | 6 |
| `.claude/CLAUDE.md` | Version lines (slice 1); code quality instructions | 1, 7 |
| `.github/workflows/tests.yml`, `release.yml` | Checks job; stated versions | 8 |

## Plan choices

These choices are in the freedom that the design gives. None changes a
behaviour that the design states.

- **Interface of `build.checks`.** It has one function for each of: the source
  set, the document set, the tool gate for one tool name, and the lint task.
  `bb.edn` calls the tool gate and a file set, then the library task with the
  set as `:default-paths`. The lint task calls the tool gate itself.
  - The empty-set failure occurs in `build.checks`, before the library task.
    The library task exits with 0 when it has no paths (`implementation.md`,
    "Library behaviour").
  - The tool gate starts the command by name, as the task does. It thus
    measures the copy that the task starts (`implementation.md`, "Design
    follow-up").
- **Lint call.** `clj-kondo --lint <files> --cache false --repro`, with no
  `--fail-level` option. The default exit status is nonzero for a warning or
  an error.
- **`bb-task-lib` coordinate.** `io.github.hugoduncan/bb-task-lib` with
  `:git/url "https://github.com/hugoduncan/bb-task-lib"` and `:git/sha`
  `cc0a059caaf6925f447b7f453770a0a9645e2760`. On 2026-12-26 this SHA was
  `master` of the public repository.
- **`babashka/process` for the JVM.** Version `0.6.27`, the newest on Clojars
  on 2026-12-26. If it does not load with Java 11 or with the `babashka/fs`
  of `build/deps.edn`, use the newest version that does, and record it.
- **Version copies.** `.claude/CLAUDE.md` gets the four lines in slice 1, so
  the comparison test is complete from its first commit.
- **Hook entries.** Each hook has `language: system`, `always_run: true` and
  `pass_filenames: false`. Its entry is `scripts/run-staged.sh` with one `bb`
  command. `code-format` uses its default, `check`.
- **`verbose` is not set.** See "Ambiguities".
- **`install-hooks` task.** A `bb.edn` task that starts
  `pre-commit install --allow-missing-config` and exits with its status.
- **Imports command.** The documented command is two commands, in this
  order:
  `rm -rf .clj-kondo/imports` and
  `clj-kondo --lint "$(clojure -Spath -A:dev:test)" --dependencies --copy-configs --skip-lint`.
  The second is the command of the workflows now. The deletion comes first
  because clj-kondo does not delete a directory that the classpath no longer
  gives.
- **Import directories in git.** Git gets exactly the third-party result of
  the imports command, which is 7 directories: `babashka/fs`,
  `cnuernber/dtype-next`, `hiccup/hiccup`, `http-kit/http-kit`,
  `io.github.tonsky/clojure-plus`, `metosin/malli` and `potemkin/potemkin`.
  The classpath stays `:dev:test`, as concept 4 states. The command also
  makes `org.hugoduncan/`, which `.gitignore` ignores.
  - The local directory has 3 more (`babashka/ffi`, `rewrite-clj/rewrite-clj`,
    `taoensso/encore`) and a different `babashka/fs`. These do not enter git.
  - A trial with the 7 directories gave the 15 known warnings, and the same
    output as with the 10 local directories (`implementation.md`, "Plan
    follow-up").

## CI installation

The design left this open ("Noted, not blocking", "Tool availability in CI").
The examination of 2026-12-26 gave these results.

- Each stated version has a Linux release file. These URLs gave HTTP 200:
  - `babashka/babashka` `v1.13.232`: `babashka-1.13.232-linux-amd64.tar.gz`,
    and `babashka-1.13.232-macos-aarch64.tar.gz` for the macOS matrix jobs.
  - `clj-kondo/clj-kondo` `v2026.04.15`: `clj-kondo-2026.04.15-linux-amd64.zip`.
  - `weavejester/cljfmt` `0.16.4`: `cljfmt-0.16.4-linux-amd64.tar.gz`.
  - `lycheeverse/lychee` `lychee-v0.24.2`:
    `lychee-x86_64-unknown-linux-gnu.tar.gz`. The program is
    `lychee-x86_64-unknown-linux-gnu/lychee` in the archive.
- `DeLaGuardo/setup-clojure@13.7.0`, which the workflows use now, has the
  inputs `bb`, `clj-kondo` and `cljfmt`. Its source makes exactly the first
  three Linux URLs from an exact version. It has no input for `lychee`.
- `taiki-e/install-action` has no manifest for `lychee`.

Choices:

- **Version step.** After the checkout, one step reads `tool-versions.txt` and
  writes each line as `name=version` to the step outputs. Each installation
  uses an output. No workflow has a version literal for the four tools.
- **Checks job** (`tests.yml`, Linux, no `needs`): checkout; version step;
  `actions/setup-java@v5` with zulu 11, as the other jobs; `setup-clojure`
  with `bb`, `clj-kondo` and `cljfmt`; a shell step that downloads the
  `lychee` archive of the stated version and puts the program on the path;
  then `bb code-lint`, `bb code-format check` and `bb link-lint`, one step
  each.
  - The format step and the link step have the condition
    `if: ${{ !cancelled() }}`, so each runs also after a failed step. The
    lint step is the first of the three and needs no condition. No step has
    `continue-on-error`, so one failed step makes the job fail.
  - Thus one run shows the result of each check, as the three commit gates
    do. The three steps do not depend on each other: each task makes its own
    file set and runs its own tool gate.
  - After a failed installation step, the format step and the link step run
    and fail also. The job fails in each case.
- **Matrix jobs.** The Babashka step moves after the checkout and the version
  step. It keeps `turtlequeue/setup-babashka@v1.8.1`, with the output as the
  version. The three clj-kondo steps are removed. No other step changes.
- **`release.yml`, "Test and Lint".** After the checkout: the version step and
  one `setup-clojure` step with `bb` and `clj-kondo`. `bb code-lint` replaces
  the generation and lint steps. The "Setup clj-kondo" step is removed.

Not shown before a CI run: that the actions install these versions on the
runners, and that Babashka gets `:deps` with Java 11 there. Slice 8 has no
push and no CI run. The first CI run of the changed `tests.yml` is step
9.10, and it shows this for the checks job and the matrix jobs.

`release.yml` starts only from `workflow_dispatch`, so step 9.10 does not run
it, and the plan has no dry run of the release workflow. The review of the
workflow diff is the only evidence for `release.yml`; criterion 10 requires
a run for the checks and a review of the diff. See "Risks and assumptions",
"`release.yml` has no run".

If Java 11 is not sufficient for Babashka to get `:deps`, the correction
covers each job that runs a `bb` task. These are the checks job and "Test
and Lint". The matrix jobs run no `bb` task.

- Checks job: `setup-java` uses the lowest LTS version that is sufficient.
- "Test and Lint": a second `setup-java` step with that version goes after
  the test step and directly before `bb code-lint`. The tests thus keep
  Java 11. The run of the checks job is the evidence for this version,
  because the two jobs use the same runner image and the same actions.

A correction of a workflow after a failed run is a new commit in step 9.10.
If the cause of the failure is also in `release.yml`, the same commit
corrects that file.
The step records the failure and the correction in `implementation.md`, and
runs CI again. If the correction changes a choice of this section, this
section is corrected in the same commit.

## Verification

- **Automated.** The two test files of concept 10 cover the file sets, the
  version comparison, the version copies and the staged run. Required cases:
  - Comparison: each example of concept 2 (`0.17` and `0.16.4`; `0.16` and
    `0.16.0`; `04` and `4`; `0.16.4-rc1` and `0.17.0-rc1` for `0.16.4`).
  - Tool output: the four lines in `implementation.md`, "Version output".
  - File sets: a hidden file, a root EDN file, a file in a new directory, a
    file in `.clj-kondo/imports`, an absent tracked file, an untracked file;
    each failure of the "File set" rows of "Failure semantics".
  - Staged run: the cases of concept 10. A test repository sets a git
    identity. No test needs Babashka or a check tool.
- **Manual.** Slice 9 checks each acceptance criterion with the real tools,
  hooks and workflows. Each defect is temporary, in a temporary clone or on a
  branch that is not merged. The step records the commands and results in
  `implementation.md`.
- **After each slice.** `clojure -M:kaocha:dev:test :all --reporter dots`, and
  each check task that exists.

## Risks and assumptions

- **Hook variables.** No trial used the `--local-env-vars` list in the staged
  run program itself (`implementation.md`). Slice 5 tests it. For a trial with
  an absent library, set `GITLIBS` to an empty directory.
- **New findings.** Each new file is in the source set or the document set, so
  it must pass the three checks. The tasks in `bb.edn` must also pass lint.
- **Import directories.** `:config-paths` names each committed import
  directory. These are the 7 directories of "Plan choices", and each has a
  `config.edn`. Slice 2 compares the lint output with the output of automatic
  loading. A later change of the `:dev:test` dependencies can change the
  result of the imports command; step 9.4 shows that git still has that
  result.
- **Criterion 10 needs GitHub.** `tests.yml` starts for a pull request, or
  for a push to `master` or `develop`. Step 9.10 thus needs two pull
  requests: one for the final revision, and one for the defect branch, which
  is not merged. If the implementer does not have the authority to push,
  step 9.10 records this as an obstacle and the user makes the runs.
- **`release.yml` has no run.** No step of this task runs the changed "Test
  and Lint" job. Its first run is the next start of the release workflow. A
  defect there stops a release before the tag and the deploy, because the
  release job needs "Test and Lint". The checks job uses the same runner
  image, the same `setup-clojure` action and the same `bb code-lint`
  command, so its run decreases this risk.
- **Criterion 7.** `info/exclude` of the bare repository ignores `/.psi/`. Use
  a new clone for `git check-ignore`.
- **Criterion 9, network off.** The method is free. On macOS,
  `sandbox-exec -n no-network` is one method.

## Ambiguities, not blocking

- **`verbose`.** `pre-commit` hides the output of a hook that passes. The
  author thus does not see the message about a temporary directory that stays.
  The design requires the message, not that the author sees it. With
  `verbose: true`, each commit shows the output of all three hooks. The plan
  does not set it.
- **Criterion 9, "this bare repository".** The install command changes the
  shared hooks directory, and thus each worktree of the maintainer. The plan
  shows the behaviour in a temporary bare clone with two worktrees, as the
  design spike did. The maintainer runs `bb install-hooks` in the real
  repository.
- **Criterion 10, "exact versions".** As the design reads it: each
  installation uses the stated version through the version step, with no
  range.
- **Babashka in the matrix jobs.** These jobs run no `bb` command. The design
  keeps the installation, so the plan keeps it.
- **`.githooks/pre-push`.** R17 removes `.githooks`, so the lint at push goes
  also. No push gate replaces it.

## Evidence obligations

`implementation.md` has three obligations. All were due at design and have a
MET entry. None is open, so none is due at plan or at implementation.

## Coverage

| Criterion | Built in slice | Checked in |
|---|---|---|
| 1, 2 | 1, 2, 3, 4 | 1 (tests), 9 |
| 3 | 1 | 1 (tests), 9 |
| 4 | 3, 4 | 9 |
| 5 | 2 | 9 |
| 6 | 2, 3 | 9 |
| 7 | 2 | 9 |
| 8 | 5, 6 | 5 (tests), 9 |
| 9 | 6 | 9 |
| 10 | 8 | 9 |
| 11 | 4 | 9 |
| 12 | 2, 3, 4, 6, 7 | 9 |

| Requirement | Slice |
|---|---|
| R1 | 1, 2 |
| R2 | 1, 3 |
| R3, R4 | 1, 4 |
| R5 | 1, 2, 3, 4 |
| R6 | 4 |
| R7 | 2, 3, 4 |
| R8, R9 | 2 |
| R10, R11 | 5, 6 |
| R12, R13 | 6 |
| R14, R16 | 8 |
| R15 | 1, 8 |
| R17 | 2, 3, 4, 6 |
| R18 | 1, 7 |

| Decision | Slice |
|---|---|
| The gates and CI check tracked files only; git gives the path lists | 1, 2 |
| The commit gate runs the tasks on an export of the index | 5, 6 |
| No hook starts Babashka with the hook variables | 5 |
| One version statement | 1, 8 |
| Task code in `build/src`; `tool-versions.txt` | 1 |
| Own lint call, library format task; explicit `:config-paths` | 2, 3 |
| A shell program for the staged run; the export is a new git repository | 5 |
| Three hooks, one export each | 6 |
| A separate CI job | 8 |
| Line length is advisory | 6 (no gate) |
| `dev/` in the paths; release workflow in scope; own exports not committed | 1, 2, 8 |

Not covered: nothing. The plan does not correct the lost changelog entry
(`task-decisions.md`, "Found, not in scope").
