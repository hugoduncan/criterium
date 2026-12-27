# 005 — Requirements

## Goal

The lint, format and link checks give a reliable result, and the same result
locally, at commit and in CI. The problem, consumers, constraints and
exclusions are in [scope.md](scope.md). The choices are in
[project-decisions.md](project-decisions.md) and
[task-decisions.md](task-decisions.md).

## Terms

- **Source set**: all tracked `.clj`, `.cljc`, `.cljs` and `.edn` files, except
  `.clj-kondo/imports`. This includes hidden files and files at the repository
  root.
- **Document set**: all tracked Markdown files, including
  `.claude/CLAUDE.md`.
- In a manual run, a tracked file that is absent from the worktree is not in
  the source set or the document set.
- **Staged tree**: the tree that git will commit, also for `git commit -a` and
  `git commit -- <paths>`.
- **Finding**: a clj-kondo error or warning, a file that `cljfmt` would change,
  or a broken relative link or heading anchor. A clj-kondo `info` message is
  not a finding.
- **Check tools**: `clj-kondo`, `cljfmt` and `lychee`.

## Requirements

### Tasks

- **R1, lint.** `bb code-lint` checks the source set. It exits with a nonzero
  status if there is a finding.
- **R2, format.** `bb code-format check` checks the source set and changes no
  file. It exits with a nonzero status if there is a finding.
  `bb code-format fix` corrects the format of the source set and changes no
  other file. `check` is the default.
- **R3, links.** `bb link-lint` checks the document set, offline. It exits with
  a nonzero status if there is a finding.
- **R4, explicit paths.** `bb link-lint` accepts paths, which replace the
  default paths. The other two tasks do not have to accept paths. If they do,
  R1 and R2 describe a run without paths.
- **R5, no empty pass.** The default run of each check examines its complete
  set. No configuration hides all the findings of a file in the set. A new
  base, component or project is included without a configuration change. A
  check whose tool is missing, cannot start or is older than the version of
  R15 fails. Its output names the tool and the necessary version. A task that
  cannot process a file in its set fails and names the file.
- **R6, outdated.** `bb outdated` reports outdated dependencies with a pinned
  antq version. It covers at least the files that the `:outdated` alias
  covers. `bb outdated --upgrade` is available. Its exit status is that of
  `bb-task-lib`.

### Repository state

- **R7, clean.** R1, R2 and R3 have no findings.
  - The corrections obey the first two constraints of the scope. If a lint
    finding is a false positive, its suppression is as narrow as clj-kondo
    permits, and it does not disable the linter for the whole repository.
  - `README.md` says that the array fix is in `0.5.253-ALPHA`, not that it is
    unreleased. A link there does not depend on a heading that the release
    workflow removes when it generates `CHANGELOG.md`.
- **R8, clj-kondo imports.** Git contains the third-party clj-kondo
  configuration of the development and test dependencies. It does not contain
  a copy of Criterium's own exports or the clj-kondo cache. Generating the
  configuration again does not make git show the own exports as new files. A
  generated copy of the own exports does not change the result of a check.
- **R9, ignore rule.** `.gitignore` ignores `.psi/metrics.edn` and
  `.psi/project.local.edn`.

### Commit gates

- **R10, gates.** With the hooks installed, `pre-commit` runs lint, format and
  link checks through the tasks of R1, R2 and R3. A commit for which git runs
  the `pre-commit` hook stops if the staged tree has a lint, format or link
  finding. A commit that only moves or deletes a file is included.
- **R11, staged content.** The gates give the result of the staged tree.
  Unstaged changes and untracked or ignored files do not change that result.
  The gates do not change files or the index.
  After a commit attempt, the unstaged changes of the author are as before.
  If the `pre-commit` configuration has unstaged changes, the framework can
  refuse the commit with a message.
- **R12, installation.** One documented command installs the hooks.
  - In a worktree or on a branch with no `pre-commit` configuration, a commit
    continues without the gates.
  - The instructions tell the owner of a checkout with `core.hooksPath` set by
    the old script how to change to the new hooks.
- **R13, offline.** After installation, the gates need no network access.

### CI

- **R14, same checks.** The test workflow runs the tasks of R1, R2 and R3, at
  least on Linux, for each pull request and each push to `develop` and
  `master`. The release workflow uses `bb code-lint` in place of its own lint
  command. A finding fails the job. No workflow has its own list of lint,
  format or link paths. In CI, files that are not in the checked-out revision,
  such as generated clj-kondo imports or build output, do not change the
  result of a check.
- **R15, versions.** The repository states one version of each check tool. It
  is the minimum version for the tasks, and each workflow that runs a check
  task installs exactly that version of its tool. Each such workflow also
  installs a pinned Babashka version that is not lower than `:min-bb-version`
  and that can run the tasks.
- **R16, other checks stay.** Each other test, validation, build and warning
  check in CI still runs, under the same conditions as before.

### Replacement and documentation

- **R17, removal.** The `lint` and `fmt` tasks, the `:cljfmt` and `:outdated`
  aliases, `.githooks` and `scripts/install-hooks.sh` do not exist.
  `bb line-length` behaves as before and is in no gate.
- **R18, instructions.** `.claude/CLAUDE.md` gives the commands of R1, R2, R3
  and R6, the command that generates the imports of R8, the hook installation,
  the check tools and Babashka with the versions of R15, and the other tools
  that these commands need. It says that `bb outdated --upgrade` can also edit
  GitHub workflows and the `deps.edn` files of `:local/root` projects, so each
  change needs a review.

## Limits

- **Untracked files.** `bb link-lint`, when run manually, can also report an
  untracked file, and can accept a link to one. This is accepted because
  `lychee` reads the file system, not the git index. The limit does not apply
  to the commit gate (R11).
- **Differences between computers.** The computer of the author can differ from
  CI in ways that the repository does not control, and can then give a
  different result. Examples are a tool that is newer than the version of R15,
  and a file system that accepts a link with the wrong letter case. CI is
  authoritative.
- **Bypass.** An author can skip the gates with `git commit --no-verify`, and
  the commit of the release workflow does not use them. Git does not run the
  `pre-commit` hook for some commits, such as automatic merge commits. CI
  checks a commit that skipped the gates at the next pull request or push of
  R14. The release commit does not start a CI run, so the next run shows a
  finding in it.

## Quality and trade-offs

- A reliable result has priority over a fast gate.
- These are development tools. A failure stops a commit or a CI job and does
  not affect library users. No recovery or retry is necessary.

## Acceptance criteria

Defects in these criteria are temporary and are not merged.

1. **Detection (R1–R3, R5).** A lint and a format defect in each of `bases`,
   `components`, `projects`, `build`, `development`, `dev` and a root EDN file
   makes the related task fail and name the file. For a root EDN file, use a
   syntax error as the lint defect. A broken relative link and a broken anchor
   do the same in `README.md`, `docs`, `munera` and `.claude/CLAUDE.md`.
2. **New area (R5).** A defect in a tracked file of a new component directory
   is found with no configuration change.
3. **Tool version (R5, R15).** With each check tool absent from `PATH`, or
   older than the version of R15, its task fails and names the tool and the
   necessary version. With a newer version, the task runs the check.
4. **Paths and fix (R2, R4).** `bb link-lint` with one path reports only that
   path. `code-format check` leaves the worktree unchanged. `code-format fix`
   corrects a format defect and leaves `.clj-kondo/imports` unchanged.
5. **Clean checkout (R7, R8).** In a new clone with no clj-kondo cache, the
   three checks pass.
6. **No change to behaviour (R7).** The default test suite and
   `clojure -M:dev:test:check-warnings` pass. The diff of the corrections
   changes no method arity, type hint or arithmetic operation in `src`.
7. **Imports (R8, R9).** `git ls-files` shows third-party imports, but no
   `org.hugoduncan` import and no cache. After the documented command generates
   the imports again, `git status` shows no own exports. `git check-ignore`
   with only `.gitignore` in effect accepts both `.psi` files.
8. **Gates (R10, R11).** A commit stops for each of: a lint defect, a format
   defect, a broken link, and the deletion of a linked document. A commit
   stops when the defect is staged but corrected only in the worktree, and when
   a staged document links to an untracked file. In each case the index and
   unstaged changes are the same before and after. A commit with no finding
   succeeds, also when an untracked document has a broken link.
9. **Installation (R12, R13).** The install command works in this bare
   repository with worktrees. A commit on a branch with no configuration
   succeeds. The documented change from a set `core.hooksPath` works. With the
   network off after installation, the gates run.
10. **CI (R14–R16).** In a CI run on the final revision, the lint, format and
    link checks pass, and this task causes no new failure. For each check, a CI
    run with a defect shows that the check fails. A review of the workflow diff
    finds the exact versions of R15, no removed check and no separate path
    list.
11. **Outdated (R6).** `bb outdated` reports each dependency file that the old
    alias reported on the same revision, and shows a fixed antq version in the
    configuration or the pinned library.
12. **Replacement (R17, R18).** A search of tracked files, apart from
    `munera`, `mementum` and `CHANGELOG.md`, finds no reference to the removed
    items. Each command in the code quality instructions runs.
