# 005 — Task decisions

- **One task (user, 2026-12-26).** The user asked for one task for all the
  recommendations. The parts share one purpose: checks that give a reliable
  result. `outdated` is the least dependent part.
- **Suggested order (user, 2026-12-26).** An input to the plan: correct the
  task paths and findings; add the clj-kondo imports, `link-lint` and
  `outdated`; replace the hooks; align CI.

The agent made the choices below from the records. The user can reverse them
before specification.

- **`dev/` is in the lint and format paths.** The agreed 4 format corrections
  include `dev/alloc_container_experiment.clj`, and one set of paths for both
  checks is simpler. The lint findings thus increase from 12 to 15.
- **The release workflow is in scope.** `release.yml` has its own copy of the
  incomplete lint command, so a change to `tests.yml` only would keep two
  definitions.
- **The repository's own clj-kondo exports are not committed as imports.**
  `.clj-kondo/config.edn` already reads them from `bases`. A second copy can
  become out of date.

## Link gate (2026-12-26)

- **The commit gate gives the result of the staged tree.** The scope review
  found that the gate could pass a link to an untracked file. The user asked
  for a correct result with no complection, no lost options and no wider scope.
  The agent selected this choice on that basis.
  - Evidence: with `mementum/state.md` staged and its link targets untracked,
    `lychee` exits 0 in the worktree and 2 on an export of the index.
  - The requirements state the result only. The design selects how the gate
    gets the staged tree.
  - The manual `bb link-lint` still reads the worktree, and `bb-task-lib` does
    not change.
  - Rejected: a gate that can pass a link to an untracked file, with a narrower
    scope. The gate and CI could then disagree, which is the problem that this
    task corrects.

## Paths for lint and format (user, 2026-12-26)

- **`code-lint` and `code-format` do not have to accept paths, but can.** The
  scope and the shared setup give paths only to `link-lint`. The requirements
  review also proposed that the two tasks fail if they get a path. This was
  rejected: `bb-task-lib` at `cc0a059` has `clj-kondo` and `cljfmt` tasks that
  accept paths, and the design can select them or tasks of this repository.

## Found, not in scope (2026-12-26)

- **Changelog entry lost.** `CHANGELOG.md` has no section for `0.5.253-ALPHA`.
  The title of `df35c26` (#161) is not a conventional commit, and `cliff.toml`
  sets `filter_unconventional = true`. The generated changelog (`4e91647`) thus
  removed the manual "Unreleased" entry and added nothing in its place. This
  caused the broken link in `README.md`. This task corrects only the link.
