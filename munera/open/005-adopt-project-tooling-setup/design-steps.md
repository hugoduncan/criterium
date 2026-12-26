# 005 — Design steps

## Architecture review

- [ ] Give the repository's task code and the staged-run program a place in the
  project structure, and state how their logic is tested. `design.md`,
  concepts 1, 2, 3 and 5, gives no directory for them. The project keeps
  automation code in `build/src/build`, with mirrored `_test` files in
  `build/test` that `tests.edn` runs. State whether the Babashka namespace
  goes there or in a different directory, and why. If it goes there, it must
  load in Babashka without the dependencies of `build/deps.edn`. State which
  automated tests, if any, cover the file sets, the version comparison and the
  staged run, and what runs them.

## Ambiguity review

- [ ] State which variables the staged run removes. Concept 5, step 2, says
  "the variables that git sets for a hook", and "Evidence" names only `GIT_DIR`
  and `GIT_INDEX_FILE`. This can mean those two, the repository variables that
  `git rev-parse --local-env-vars` lists, or each `GIT_*` variable. Git also
  sets variables such as `GIT_PREFIX`, `GIT_AUTHOR_NAME`, `GIT_EXEC_PATH` and,
  for `git -c`, `GIT_CONFIG_PARAMETERS`.
- [ ] State the comparison of versions with different numbers of segments.
  Concept 2 compares "the numeric segments, from the left", but does not say if
  `0.17` passes for `0.16.4`, or if `0.16` is equal to `0.16.0`. State also
  what occurs with a suffix, such as `0.16.4-rc1`.
- [ ] Give the path of the version statement and its four exact names. Concept
  2 calls it "one tracked plain-text file". The tasks, two workflows, the
  failure messages and the instructions share this interface, and the name for
  Babashka can be `babashka` or `bb`.
