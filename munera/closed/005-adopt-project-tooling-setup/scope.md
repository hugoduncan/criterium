# 005 — Adopt the shared project tooling setup

## Problem

The quality checks of this repository do not give a result that you can rely
on. A check can pass and examine nothing, and the local checks and CI can
disagree about the same source.

Evidence from 2026-12-26, at `fdc76a5`:

- `bb fmt check` always passes. It uses the default paths `src` and `test` at
  the repository root, and these do not exist. The `cljfmt` CLI 0.16.4 finds 4
  incorrectly formatted files among the tracked files. The `:cljfmt` alias
  pins 0.9.0, which finds different files.
- `bb lint` fails with 12 warnings. CI lints only `bases projects`, so it does
  not show the 10 warnings in `components`. `bb lint` does not lint `dev/`,
  which has 3 more. CI uses clj-kondo 2024.09.27; the local version is
  2026.04.15.
- CI does not check formatting.
- `.githooks/pre-commit` discards `cljfmt` errors. It also stages whole files
  again, so it can commit changes that the author did not stage. The hooks are
  not installed in this checkout.
- Nothing checks links. `README.md` has a broken link to
  `CHANGELOG.md#unreleased`.
- The `:outdated` alias uses antq `RELEASE`, so its result is not reproducible.

The shared project tooling setup defines a common solution for these projects.
It is a local repository with no remote:
`~/projects/hugoduncan/project-tooling-setup/project-tooling-master`,
`README.md` at `1423085`.

## Consumer and benefit

- The maintainer and coding agents, who run the checks before a commit. A pass
  means that the source was checked with the same definition as in CI.
- CI and the release workflow, which use the same definition of each check.
- Contributors, who find the same task names as in the related projects.

## Minimum outcome

- One command for each of lint, format and links checks all the applicable
  tracked files, and fails when there is a finding.
- The repository passes these three checks.
- A commit with a lint, format or link finding is stopped, if git runs the
  `pre-commit` hook for it. The gate does not change what the author staged
  without the author's knowledge.
- The tasks, their configuration, the files that they examine and the minimum
  tool versions are the same locally, in the commit gate and in CI. For the
  same source, the result is thus the same, except for differences in the
  author's computer that the repository does not control. Examples are a newer
  tool and a file system that ignores letter case. CI is authoritative.
- One command reports outdated dependencies with a pinned tool version.
- A new checkout has the third-party clj-kondo configuration that lint needs.
- The contributor instructions name the commands that exist.

## Applicable parts of the setup

### Implement

| Part of the setup | Current state |
|---|---|
| `code-lint` task | `lint`, with incomplete paths |
| `code-format [check\|fix]` task, with the `cljfmt` CLI | `fmt`, which checks nothing |
| `link-lint` task, from `bb-task-lib` | None |
| `outdated` task, from `bb-task-lib` | `:outdated` alias |
| `pre-commit` framework | `.githooks` and `scripts/install-hooks.sh` |
| Commit gates for `code-lint`, `code-format` and `link-lint` | Custom hooks, not installed |
| `.clj-kondo/imports` in git | Ignored by `.gitignore` |
| `.psi/metrics.edn` ignored | Ignored only by the local `info/exclude` |

The new tasks and hooks replace the old ones. There are no aliases for the old
names (`AGENTS.md`: no backward compatibility).

### Rely on

- `bb-task-lib` supplies the behaviour of `link-lint` and `outdated`. This task
  configures them and does not change the library. Its `master` at `cc0a059`
  contains both.

### Already satisfied

- Babashka for automation, the Polylith layout and publication on Clojars.

### Exceptions

- **Vale and `style-lint`.** The setup requires them for writing projects.
  Criterium is not one.

## Constraints and invariants

- The public API and the behaviour of the published artifacts of Criterium do
  not change. Corrections of lint and format findings do not change benchmark
  semantics, type hints or primitive arithmetic.
- The 10 warnings in `components` appear to be false positives about
  overloaded `definterface` methods. A correction must not remove or change an
  arity to satisfy the linter.
- All existing CI checks stay, including `check-warnings`, which stays outside
  the commit gates.
- `.clj-kondo/imports/org.hugoduncan` is a copy of the exports in
  `bases/*/resources/clj-kondo.exports`. The exports stay the only definition
  in git.
- Third-party files in `.clj-kondo/imports` are not subject to the format
  check of this repository.
- The commit gates need no network access after installation.
- Worktrees share one hooks directory, and many older branches have no
  `pre-commit` configuration. The gate must not stop commits on those branches.
- A checkout that ran the old install script has `core.hooksPath` set. The
  instructions must cover the change from that state.
- CI installs Babashka 0.7.0, but `bb.edn` requires 0.8.0 or later. CI needs a
  version that can run the tasks.

## Exclusions

- **Line length.** It is not a commit gate or a CI check. `bb line-length`
  stays as a manual task. The 1182 existing violations stay.
- **Dependency upgrades.** This task does not upgrade dependencies. `outdated` is
  not a gate, because its result changes without a change to the source. The
  versions of the check tools are in scope.
- **Web links.** `link-lint` checks relative links and heading anchors only.
- **codox templates.** The two HTML files in `test-resources/codox` refer to a
  file that exists only in generated output. They are not documents to check.
- **C++ sources.** The setup has no rule for them.
- **Shared psi configuration.** `.psi` stays local, apart from the ignore rule.

## Success criteria

- An intentional lint, format or link defect in any applicable area makes the
  local command, the commit gate and CI fail. A defect that only a difference
  in the author's computer hides makes CI fail.
- With no defect, all three pass on the same revision.
- No reference to the replaced tasks, aliases, hooks or script remains in
  current instructions, configuration or workflows.
