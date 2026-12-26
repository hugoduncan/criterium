# 005 — Design steps

## Architecture review

- [x] Give the repository's task code and the staged-run program a place in the
  project structure, and state how their logic is tested. `design.md`,
  concepts 1, 2, 3 and 5, gives no directory for them. The project keeps
  automation code in `build/src/build`, with mirrored `_test` files in
  `build/test` that `tests.edn` runs. State whether the Babashka namespace
  goes there or in a different directory, and why. If it goes there, it must
  load in Babashka without the dependencies of `build/deps.edn`. State which
  automated tests, if any, cover the file sets, the version comparison and the
  staged run, and what runs them.

## Ambiguity review

- [x] State which variables the staged run removes. Concept 5, step 2, says
  "the variables that git sets for a hook", and "Evidence" names only `GIT_DIR`
  and `GIT_INDEX_FILE`. This can mean those two, the repository variables that
  `git rev-parse --local-env-vars` lists, or each `GIT_*` variable. Git also
  sets variables such as `GIT_PREFIX`, `GIT_AUTHOR_NAME`, `GIT_EXEC_PATH` and,
  for `git -c`, `GIT_CONFIG_PARAMETERS`.
- [x] State the comparison of versions with different numbers of segments.
  Concept 2 compares "the numeric segments, from the left", but does not say if
  `0.17` passes for `0.16.4`, or if `0.16` is equal to `0.16.0`. State also
  what occurs with a suffix, such as `0.16.4-rc1`.
- [x] Give the path of the version statement and its four exact names. Concept
  2 calls it "one tracked plain-text file". The tasks, two workflows, the
  failure messages and the instructions share this interface, and the name for
  Babashka can be `babashka` or `bb`.

## Inconsistency review

- [x] Correct the number of version copies. Concept 2 says that
  `:min-bb-version` "is the only second copy of a version". R18 also requires
  the versions of the check tools and Babashka in `.claude/CLAUDE.md`, and
  concept 9 accepts R18 as stated. Name this copy in concept 2, and state how
  the copies stay equal to the version statement.
- [x] Make "Principle" and the project decision "Checks read tracked files
  only" agree with the limits. They say that the result depends only on the
  tracked files, the tool and its version. `requirements.md`, "Untracked
  files", says that a manual `bb link-lint` can accept a link to an untracked
  file, and the design keeps that limit. An untracked configuration file can
  also change a manual run: with an untracked `lychee.toml` that excludes all
  links, `lychee` accepts a broken link. State which runs the principle covers
  (the staged run and CI), and correct `project-decisions.md` also, because it
  is a candidate for promotion.
- [x] Make the policy in "Failure semantics" agree with its table. The policy
  says that each failure gives a nonzero exit status and that no failure gives
  a pass. The row "Temporary directory cannot be deleted" says "Message only;
  the status of the task stays", so a staged run that passes its check exits
  with 0 after this failure. State this row as an exception to the policy, with
  the reason, or make this failure give a nonzero status.

## Plan ambiguity review

- [x] State which import directories go into git, and make the documented
  command generate exactly those. `plan.md`, "Import directories", says "10
  third-party directories", which is the local content of
  `.clj-kondo/imports`. The imports command of "Plan choices", in an empty
  directory, makes only 7 (`implementation.md`, plan ambiguity review). Design
  concept 4 says that git contains what the command generates from the
  `:dev:test` classpath. Step 2.2 does not say if the old directory is deleted
  before the generation. Select one: the 7 directories, with a deletion
  first; or a command with more aliases, because the source set includes
  `build/`, whose dependencies are not on the `:dev:test` classpath. If the
  classpath changes, correct `design.md`, concept 4, first. Then correct the
  count in `plan.md` and step 2.2, and make sure that the 15 known warnings
  of step 2.3 are still the expected result.
- [x] State when the first CI run of the changed workflows occurs.
  `plan.md`, "CI installation", says "The first CI run of slice 8 shows
  this", and gives a Java correction that depends on it. In `steps.md`, slice
  8 is complete after a review of the diff, and only step 9.10 has a CI run
  and the rule for no authority to push. State if slice 8 includes a push and
  a run, or if the first run is step 9.10. State also where a workflow
  correction after a failed run is recorded.

## Second plan ambiguity review

- [ ] State how one CI run shows the result of each check, and how many
  defect runs step 9.10 needs. `plan.md`, "Checks job", gives the three tasks
  "one step each", but does not say if a step runs after an earlier step
  fails. By default it does not. Step 9.10 says "a CI run with a defect for
  each of lint, format and links", which can mean one run with three defects
  or three runs. With the default and one run, the lint step fails and the
  format and link steps do not run, so criterion 10 ("for each check, a CI
  run with a defect shows that the check fails") is not shown. Select one:
  each check step also runs after a failed check step, and one defect run is
  sufficient; or the default, and one defect run for each check. Correct
  `plan.md`, "Checks job", and step 9.10 to agree.

## Second plan inconsistency review

- [ ] Make the plan agree with the trigger of `release.yml`. `plan.md`, "CI
  installation", and steps 8.3 and 9.10 say that step 9.10 is the first CI
  run of "the changed workflows", and that this run shows the installations
  on the runners. `release.yml` starts only from `workflow_dispatch`, so the
  pull request and the push of step 9.10 run `tests.yml` only. No step runs
  the changed "Test and Lint" job. State one: a review of the diff is the
  only evidence for `release.yml` (criterion 10 requires a run for the
  checks and a review of the workflow diff); or step 9.10 also starts a dry
  run of the release workflow. Correct the sentences that say "the changed
  workflows".
  - In the same section, the Java correction applies "in the checks job
    only". The "Test and Lint" job also runs `bb code-lint` with Java 11,
    and Babashka resolves `:deps` before each task (`design.md`, "Evidence").
    Make the correction cover each job that runs a `bb` task, or give the
    reason that it does not.
