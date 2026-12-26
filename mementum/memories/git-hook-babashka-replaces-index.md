❌ A git hook must not start Babashka while `GIT_DIR` and `GIT_INDEX_FILE` are set. If `bb` must then get a git dependency from `:deps`, the checkout replaces the index of the project. In a scratch repository, 3 files became 214 files of the dependency.

It occurs only when the dependency is not in `~/.gitlibs`, so it can stay hidden on the author's computer.

Remove the hook variables in a shell program before the first `bb` command.
