❌ A process that git starts can write to the wrong repository. Git sets `GIT_DIR` and `GIT_INDEX_FILE` for hooks, and `git rebase --exec` sets `GIT_DIR` in a linked worktree. A child `git` then ignores its current directory.

Two cases occurred (task 005):

- Babashka in a hook got a git dependency from `:deps`. The checkout replaced the index of the project: 3 files became 214 files of the dependency. It occurs only when the dependency is not in `~/.gitlibs`, so it can stay hidden. For a trial, set `GITLIBS` to an empty directory.
- Tests that made temporary repositories added a commit to the repository in `GIT_DIR`, and changed its index, `user.name` and `core.hooksPath` (`4265b5f`).

🔁 Remove each variable that `git rev-parse --local-env-vars` lists. Do not write your own list.

- Hook: do this in a shell program before the first `bb` command, but read the index first. `GIT_INDEX_FILE` can be a relative path. Use `scripts/run-staged.sh`.
- Test that starts git: give each process the environment from `build.git-env/isolated-env`.
