# 005 — Design

This design satisfies [requirements.md](requirements.md). It uses the terms of
that file. The spikes of 2026-12-26 are in "Evidence".

## Principle

In the staged run and in CI, the repository gives a check three inputs only:
the tracked files, the check tool, and the tool version. In the staged run, the
tracked files are the files of the staged tree. Each concept below removes one
other input (an untracked file, a cache, a home configuration, a second path
list, a different version number).

A manual run in the work tree uses the same file sets, but the principle does
not cover it fully. The tools read the file system, so an untracked file can
change the result: `link-lint` can accept a link to an untracked file, and an
untracked `lychee.toml` can exclude links. The limits "Untracked files" and
"Differences between computers" of the requirements stay.

## Concepts

### 1. File sets

One function gives the source set and one gives the document set. Each asks
git for the tracked files of the current work tree, with the current index,
and keeps the files that exist. The source set keeps the four extensions and
drops `.clj-kondo/imports/`. The document set keeps `*.md`.

- Owner of R1–R3 (complete set), R5 (new area, hidden files) and the "absent
  file" term.
- The sets are the only path lists. The tasks, the gates and CI use them.
- Each tool gets the set as explicit file arguments, in git order. No
  directory walk occurs, so the ignore rules and hidden-file rules of a tool
  do not apply.
- Defined domain: a git work tree; a non-empty set; no path that starts with
  `-`. The document set has two more conditions, because `lychee` gives only a
  warning and exit status 0 for a file that it does not examine:
  - Each path is one that `lychee` reads as a literal path. It has no `*`, `?`
    or `[`, which make a glob pattern, and does not start with a URL scheme,
    such as `https:`.
  - The content of each file is valid UTF-8.

  Outside this domain the function fails (see "Failure semantics").

### 2. Version statement and tool gate

The version statement is the tracked plain-text file `tool-versions.txt` at the
repository root. It states the version of Babashka and of each check tool. Its
first content is the versions on the computer of the maintainer on 2026-12-26,
with which the spikes ran:

```text
babashka 1.13.232
clj-kondo 2026.04.15
cljfmt 0.16.4
lychee 0.24.2
```

Each line is one name, one space and one version. The four names are exact.
The command of `babashka` is `bb`; each other name is also the command. A
version is two or more decimal numbers with dots between them, with no prefix
and no suffix. The file has no comments.

- The tool gate runs before each check. It gets the first version in the output
  of `<command> --version`, without a `v` prefix, and compares it with the
  stated version. An equal or newer version passes.
- The comparison is by segment, from the left, as decimal integers. A missing
  segment is 0. Thus `0.17` is newer than `0.16.4`, `0.16` is equal to
  `0.16.0`, and `04` is equal to `4`.
- A suffix is text that follows the last number with no space, such as `-rc1`
  or `-SNAPSHOT`. If the numbers are equal, a version with a suffix is older
  than the stated version and fails. If the numbers are not equal, the suffix
  has no effect. Thus, for `0.16.4`, `0.16.4-rc1` fails and `0.17.0-rc1` passes.
- The workflows read the same file and install exactly the stated versions.
  A workflow contains no version literal for these tools.
- Two other files contain copies of versions. `:min-bb-version` in `bb.edn` has
  the stated Babashka version, because no check shows that an older version can
  run the tasks. `.claude/CLAUDE.md` contains the four lines of the version
  statement, for R18. No task or workflow reads a version from
  `.claude/CLAUDE.md`. A test compares both copies with the version statement
  (concept 10). If the copies differ, the test suite fails.
- Owner of R15 and the version part of R5.

### 3. Check tasks

| Task | Tool gate | Files | Runs |
|---|---|---|---|
| `code-lint` | clj-kondo | source set | clj-kondo, in this repository's task code |
| `code-format [check\|fix]` | cljfmt | source set | the `cljfmt` task of `bb-task-lib` |
| `link-lint [path ...]` | lychee | document set | the `lychee` task of `bb-task-lib` |

- The set is the default paths of the library task. `link-lint` paths and
  `code-format` paths replace the set (R4). With paths, `link-lint` does not
  make the document set, so a defect in a different document has no effect.
  `code-lint` accepts no argument and fails if it gets one.
- The exit status is that of the tool. clj-kondo exits with 0 when it has only
  `info` messages.
- The repository's task code is one namespace, `build.checks`, in
  `build/src/build/checks.clj`. It contains concepts 1 and 2 and the lint call.
  It is in the source set. `build/src` is on the `:paths` of `bb.edn`.
  Concept 10 gives the reason for this location.
- `bb-task-lib` is a `:deps` entry of `bb.edn`, pinned to the full SHA of
  `cc0a059`.

### 4. Lint that reads tracked files only

- The lint call uses `--cache false` and `--repro`. It reads and writes no
  cache, and ignores the home configuration.
- `.clj-kondo/config.edn` sets `:auto-load-configs false` and names each
  committed import directory in `:config-paths`, before the two export
  directories in `bases`. An import directory that the file does not name has
  no effect.
- Git contains the imports that the documented command generates from the
  `:dev:test` classpath. `.gitignore` ignores `.clj-kondo/imports/org.hugoduncan/`
  and no longer ignores `.clj-kondo/imports/`. No task wraps the command.
- The `:output :exclude-files` entry is removed. It hides all findings of the
  tracked file `bases/criterium/src/data_readers.clj`, which has none.
- Owner of R8, acceptance criterion 5 and the lint part of R14.

### 5. Staged run

The staged run is one tracked POSIX shell program, `scripts/run-staged.sh`. It
gets a command and runs it on the staged tree:

1. It makes a temporary directory and writes the index there. It uses the
   index that git gives to the hook, so `git commit -a` and
   `git commit -- <paths>` are correct. It omits each intent-to-add entry
   that git will not commit.
2. It removes from its environment each variable that
   `git rev-parse --local-env-vars` lists. These are the "hook variables" in
   this document. They connect a process to one repository, for example
   `GIT_DIR`, `GIT_INDEX_FILE`, `GIT_PREFIX` and `GIT_CONFIG_PARAMETERS`. Other
   `GIT_*` variables, such as `GIT_EXEC_PATH` and `GIT_AUTHOR_NAME`, stay,
   because they do not select a repository. Step 1 comes first and runs in the
   directory in which git starts the hook, because it needs these variables and
   `GIT_INDEX_FILE` can be a relative path.
3. It makes the directory a new git repository in which each file is tracked.
4. It runs the command in that directory. Concept 1 thus gives the staged
   sets, with no knowledge of the gate. `bb.edn`, the task code and all
   configuration are the staged versions.
5. It deletes the directory and exits with the status of the command, also if
   the deletion fails (see "Failure semantics").

It reads the index and the object store of the project and writes only the
temporary directory. Owner of R11 and of the staged tree in R10.

Babashka must not start with the hook variables. If it then gets a git
dependency, the checkout of that dependency replaces the index of the project
(see "Evidence"). For this reason the program is a shell program and not a
Babashka task, and step 2 comes before the first `bb` command.

### 6. Hooks

`.pre-commit-config.yaml` has three local hooks with the `system` language.
Each gives one of `bb code-lint`, `bb code-format` and `bb link-lint` to the
staged run. Each runs for each commit and gets no file names, because a move
or a deletion can cause a finding in a file that is not in the commit.

- `bb install-hooks` runs `pre-commit install --allow-missing-config`. The
  framework installs into the shared hooks directory of the bare repository.
  With that option, a commit with no configuration continues (R12).
- The framework refuses to install when `core.hooksPath` is set, and names
  `git config --unset-all core.hooksPath`. The instructions give that command.
- The hooks have no remote repository and no managed environment. The first
  `bb` command, which is the install command, gets `bb-task-lib`. Later gate
  runs need no network (R13). The classpath cache of Babashka is not in the
  project directory, so a run in a new directory uses it.
- The hooks of `pre-commit/pre-commit-hooks` in the shared setup are not
  used. They change files (R11) and need the network at the first run.

### 7. CI

- `tests.yml` gets one Linux job for the checks. It checks out the revision,
  reads the version statement, installs Babashka and the three tools, and
  runs the three tasks. It builds nothing and resolves no project classpath.
  It supplies a JVM, which Babashka can need to get `:deps`.
- The matrix jobs lose the clj-kondo installation, the import generation step
  and the lint step. All other steps stay (R16). Their Babashka installation
  uses the stated version.
- In `release.yml`, the "Test and Lint" job installs the stated Babashka and
  clj-kondo, and runs `bb code-lint` in place of the generation and lint
  steps.
- The actions that install the tools are a plan choice.

### 8. Outdated

`bb outdated` is the `outdated` task of `bb-task-lib` with its default antq
version, `2.11.1276`. The library SHA fixes that version, so `bb.edn` does not
repeat it. antq examines the repository directory, as the old alias did.

### 9. Corrections

- Format: `code-format fix` on the 4 files.
- Lint: the 3 unused bindings and the 2 redundant coercions in tests and `dev`
  are corrected in the code. Each of the 10 `:protocol-method-arity-mismatch`
  warnings gets an inline ignore for that linter only, on the smallest form
  that clj-kondo accepts. No arity, type hint or arithmetic changes.
- `README.md`: "the array fix in 0.5.253-ALPHA", as plain text with no link.
  `CHANGELOG.md` has no section for that release.
- Removal and instructions: as R17 and R18 state. `.gitignore` gets
  `.psi/metrics.edn`.

### 10. Code location and tests

The project keeps its automation code in `build/src/build` and the tests in
`build/test/build`. The task code follows this structure. `scripts/` keeps the
shell program; `scripts/install-hooks.sh` is removed (R17).

- `build.checks` must load in Babashka and on the JVM. It requires only
  `babashka.fs`, `babashka.process` and Clojure namespaces that both supply. It
  does not require `bb-task-lib` or another `build` namespace. Babashka
  contains the two libraries, so `bb.edn` does not need the dependencies of
  `build/deps.edn`. `build/deps.edn` gets `babashka/process` for the JVM.
- `bb.edn` connects `build.checks` to the tasks of `bb-task-lib`.

| Test file in `build/test/build` | Covers |
|---|---|
| `checks_test.clj` | The file sets, in temporary git repositories: extensions, exclusions, hidden, absent and untracked files, and the failures, which include the document names and content that `lychee` does not examine. The version statement, the reading of tool output and the comparison, with text as input. The two copies of versions. |
| `run_staged_test.clj` | `scripts/run-staged.sh`, in a temporary git repository: staged content, untracked files, intent-to-add entries, the removed variables, the exit status, and an unchanged index and work tree. The command is a git or shell command. |

The default Kaocha suite runs these tests, because `tests.edn` contains
`build/test`. Thus they run locally, in the matrix jobs and in the "Test and
Lint" job. They need git and a POSIX shell, but not Babashka or a check tool.
The acceptance criteria cover the calls to the real tools, the hooks and the
workflows. No automated test covers these.

## Data values

| Value | Trust | Type and domain | Size |
|---|---|---|---|
| Tracked path list | From git; not trusted as arguments | Relative paths | About 400 sources, 60 documents; realised in full |
| Version statement | Tracked | Lines of `name version`, as in concept 2; 4 names | 4 lines |
| Tool version output | Not trusted | Text; the first version in it is used | 1 line |
| Command-line arguments | Not trusted | `check`, `fix`, paths; the command of the staged run | Small |
| Hook variables | From git | Step 1 of the staged run uses them; step 2 removes all of them | About 15 names |
| Tool output | Passed through, not parsed | Text and exit status | Streamed |

Paths go to a tool as separate arguments, with no shell. The argument list is
small compared with the system limit for a repository of this size.

## Failure semantics

One policy applies, with one exception: each failure writes a message to the
error stream and gives a nonzero exit status. No such failure gives a pass.
Nothing retries or recovers.

The exception is a failure to delete the temporary directory of the staged run.
It writes a message, but does not change the exit status, so a check that passed
still passes. Reason: the deletion comes after the result is known. A directory
that stays does not change the result of the staged tree, which the gate must
give (R11), and is not a finding.

| Condition | Detected by | Result |
|---|---|---|
| Tool missing, cannot start, older, or version not readable | Tool gate | Fail; name the tool and the stated version |
| Tool absent from the version statement, its line not valid, or the file absent | Tool gate | Fail; name the file and the tool |
| Not a git work tree, or git fails | File set | Fail; give the git message |
| Empty set | File set | Fail; name the set |
| Path that starts with `-` | File set | Fail; name the file |
| Document path that `lychee` reads as a glob pattern or a URL | File set | Fail; name the file |
| Document that is not valid UTF-8 | File set | Fail; name the file |
| Source file that clj-kondo or `cljfmt` cannot parse | The tool | Fail; the tool names the file |
| Argument to `code-lint`; no command for the staged run | Task or staged run | Fail; give the usage |
| Index cannot be written, the hook variables cannot be listed, or the new repository cannot be made | Staged run | Fail; the command does not run; the directory is deleted |
| Temporary directory cannot be deleted | Staged run | The exception: message only; the exit status is the same as after a successful deletion |
| `bb-task-lib` not available and no network | Babashka | Each `bb` task fails before it starts |
| `pre-commit` missing or `core.hooksPath` set | `pre-commit` | The install command fails with its message |

After a staged run, also a failed one, the index, the work tree and the object
store are as before. Only the temporary directory can stay, in the system's temporary
location.

## Evidence

Spikes on 2026-12-26 with the stated versions. Each used a temporary copy.

- **Cache (obligation 1).** A file with a call to `malli.core/validate` with
  no arguments, and the complete source set. Empty cache: 15 warnings. Cache
  filled from the `:dev:test` classpath: 15 warnings and 1 error. With
  `--cache false`, with and without the filled cache: 15 warnings, and the
  same output as the empty cache. A wrong arity for a function of this
  repository is still found with `--cache false`. CI uses the same option, so
  it has no cache to differ.
- **`bb-task-lib` in `:deps` (obligation 2).** Babashka resolves `:deps`
  before each task, also a task that does not use the library, and before
  `bb tasks`. `bb --version` is not affected. With the library in `~/.gitlibs`:
  no measurable delay (15 ms with and without the entry), also in a new
  directory and with the network blocked. With the library absent and the
  network blocked: each task exits with 1 and "Error building classpath". Thus
  `bb dev` and `bb line-length` need one run with network access for each
  computer and each change of the SHA.
- **Imports (obligation 3).** With automatic loading, an added, untracked
  import directory that disables `:invalid-arity` hides an error. With
  `:auto-load-configs false` and explicit `:config-paths`, the output is the
  same with and without that directory, and the same as automatic loading
  gives for the committed imports. The two workflows have no generation step
  after this task. The staged run and a new checkout have no untracked files.
- **Staged run.** In a bare repository with a worktree, with the hook from
  `pre-commit install --allow-missing-config`: the hook gets the correct index
  for a normal commit, `commit -a` and `commit -- <path>`. A staged defect
  that is corrected in the work tree stops the commit. A defect only in the
  work tree or in an untracked file does not. The status, both diffs and the
  file list are the same before and after. A commit on a branch with no
  configuration succeeds, also in a second worktree. An intent-to-add entry
  is absent from the export for a normal commit and present for `commit -a`.
  The export of 516 files takes 0.1 s.
- **Hook variables.** In a hook, git sets `GIT_DIR` and `GIT_INDEX_FILE`. With
  these set and `bb-task-lib` absent from `~/.gitlibs`, one `bb` command
  replaced the index of a test repository with the files of the library. With
  the variables removed, as in step 2 of the staged run, the same command got
  the library and the test repository did not change. A second trial removed
  the variables that `git rev-parse --local-env-vars` lists, for
  `git -c user.name=... commit` in a normal checkout and in a worktree, with an
  empty library directory. Babashka got the library from a local git URL, and
  the index did not change.
- **Untracked configuration.** `lychee` exits with 2 for a file with a broken
  link, and with 0 after an untracked `lychee.toml` excludes all links.
- **Code location.** With `build/src` on `:paths`, Babashka loads a namespace
  that requires `babashka.fs` and `babashka.process`, also when a different
  file in that directory requires `clojure.tools.build.api`.
- **Tools.** `cljfmt check` with explicit files examines `.edn` files, takes
  6 s for the source set, and exits with 2 and the file name for a file that
  it cannot parse. clj-kondo reports a syntax error in a root EDN file.
  `lychee` on the document set finds only the `README.md` link.

## Decisions

Inherited: the three project decisions and the task decisions of the task.

New, for the project (in [project-decisions.md](project-decisions.md)):

- **The gates and CI check tracked files only.** Alternative: fill the cache
  before each lint. Rejected: it needs the project classpath, so the gate needs the
  network, and a local cache can still be out of date.
- **Git gives the path lists.** Alternative: directory globs in `bb.edn`.
  Rejected: this is the cause of the empty pass, and a new area needs a
  change.
- **The commit gate runs the tasks on an export of the index.** Alternative:
  rely on the stash of the framework. Rejected: untracked and ignored files
  stay, so a link to an untracked file passes.
- **No hook starts Babashka with the hook variables.** See concept 5.
- **One version statement.** Alternative: literals in each workflow.
  Rejected: independent copies of each version, which is how CI and the local
  tools became different. A test compares the two copies that stay.

New, for this task:

- **The task code is in `build/src`.** Alternative: a separate directory for
  Babashka code. Rejected: a second location for automation code, and its tests
  need a new entry in `tests.edn` or a second test runner.
- **`tool-versions.txt`, not `.tool-versions`.** Version managers read
  `.tool-versions` and can then change the tools on the author's computer.
- **Own lint call, library format task.** The library `clj-kondo` task has no
  cache option. The library `cljfmt` task gives the necessary behaviour.
- **Explicit `:config-paths`.** Alternative: run each lint on an export.
  Rejected for manual runs: more work for each run, and file names in the
  output that are not those of the work tree.
- **A shell program for the staged run.** Alternative: a `bb staged` task,
  with the index given to the inner task through git variables. Rejected: the
  spike showed that Babashka with those variables can replace the index.
- **The export is a new git repository.** Alternative: the tasks walk the
  directory when it is not a work tree. Rejected: two ways to make the sets.
- **Three hooks, one export each.** Alternative: one hook and one export.
  Rejected: an export takes 0.1 s, and three hooks give one result and one
  `SKIP` name for each check.
- **A separate CI job.** Alternative: steps in each matrix job. Rejected: the
  checks then run 4 times, after the tests, in a tree with build output.

## Trade-offs

- Lint no longer finds a wrong arity for a function of a dependency. The
  tests and `check-warnings` still use those calls.
- A new import has an effect only after an edit of `:config-paths`. If the
  edit is missing, the result is the same locally and in CI.
- A change of the library SHA needs the network one time, also for the gates
  and for tasks that do not use the library.
- The gate takes about 8 s, mostly for `cljfmt`.
- Lint runs on Linux only in CI. Before, it ran on macOS also.

## Coverage

| Criterion | Supported by |
|---|---|
| 1, 2 | Concepts 1 and 3 |
| 3 | Concepts 2 and 10 |
| 4 | Concepts 1 and 3; the library tasks |
| 5 | Concept 4 |
| 6 | Concept 9 |
| 7 | Concepts 4 and 9 |
| 8 | Concepts 5 and 6 |
| 9 | Concept 6 |
| 10 | Concepts 2 and 7 |
| 11 | Concept 8 |
| 12 | Concept 9 |

R1–R5: concepts 1–3. R6: 8. R7, R9, R17, R18: 9. R8: 4. R10–R13: 5 and 6.
R14–R16: 2 and 7. The three limits of the requirements stay as written.

## Noted, not blocking

- **Criterion 10, "finds the exact versions".** The workflows contain no
  version literal. The review finds that each installation uses the stated
  version, not a range.
- **R13 and a later SHA change.** "After installation" is read as: after the
  first `bb` command with the current `bb.edn`.
- **R17, "`bb line-length` behaves as before".** Its behaviour on its input is
  the same. It now needs `bb-task-lib` to be available, as each task does.
- **Tool availability in CI.** No spike showed that the stated versions can be
  installed on the Linux runner, or which JVM Babashka needs there. The plan
  must examine this before the workflow changes.

Ready to plan.
