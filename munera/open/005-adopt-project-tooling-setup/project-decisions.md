# 005 — Project decisions (candidates for promotion)

- **Shared tooling setup (user, 2026-12-26).** Criterium follows the General
  and Clojure sections of the project tooling setup (`README.md` at `1423085`).
  It does not use Vale, because it is not a writing project.
- **One definition for each check (user, 2026-12-26).** The commit gates and CI
  run the same `bb` tasks. The repository states one version of each tool. CI
  installs that version, and the tasks accept it or a newer one, because these
  tools can have frequent updates. Reason: different paths and versions hid 10
  warnings from CI.
- **Line length is advisory (user, 2026-12-26).** `bb line-length` is a manual
  task, not a gate. Reason: with 1182 violations, a gate on whole files stops
  or reformats unrelated work. An automatic fix also damaged an error message
  before (`b70d076`).

The agent made the choices below in the design (2026-12-26). The reasons and
the rejected alternatives are in [design.md](design.md), "Decisions".

- **Checks read tracked files only.** Git gives the path lists. Lint uses no
  cache and no home configuration, and loads only the imports that
  `.clj-kondo/config.edn` names.
- **The commit gate runs the tasks on an export of the index.**
- **No hook starts Babashka with the hook variables of git.** If Babashka then
  gets a git dependency, the checkout replaces the index of the project.
- **One version statement.** One tracked file states the versions of Babashka
  and the check tools. The tasks and the workflows read it.
