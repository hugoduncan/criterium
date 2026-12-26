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
