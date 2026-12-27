#!/bin/sh
# Run a command on the staged tree, in a temporary git repository.
#
# The command gets only the files that git will commit.  Unstaged changes and
# untracked files do not change its result.  The program reads the index and
# the object store of the project, and writes only a temporary directory.
#
# This is a shell program, and not a Babashka task, for one reason.  Git starts
# a hook with variables such as GIT_DIR.  If Babashka gets a git dependency
# with these variables set, the checkout replaces the index of the project.

fail() {
  echo "run-staged: $1" >&2
  exit 1
}

if [ $# -eq 0 ]; then
  echo "Usage: scripts/run-staged.sh command [argument ...]" >&2
  exit 1
fi

work=$(mktemp -d "${TMPDIR:-/tmp}/run-staged.XXXXXX") ||
  fail "cannot make a temporary directory"

# The result is known before the deletion, so a failed deletion only gives a
# message.
clean_up() {
  status=$?
  rm -rf "$work" || echo "run-staged: cannot delete $work" >&2
  exit "$status"
}
trap clean_up EXIT
trap 'exit 129' HUP
trap 'exit 130' INT
trap 'exit 143' TERM

# Write the index, before the directory or the environment changes.
# GIT_INDEX_FILE can be a relative path.  The comparison with the empty tree
# lists each entry that git will commit, thus not the intent-to-add entries.
mkdir "$work/tree" &&
  empty_tree=$(git hash-object -t tree /dev/null) &&
  git diff-index --cached --name-only --no-renames --ita-invisible-in-index \
    -z "$empty_tree" >"$work/paths" &&
  git checkout-index --ignore-skip-worktree-bits --prefix="$work/tree/" \
    -z --stdin <"$work/paths" ||
  fail "cannot write the staged files"

hook_variables=$(git rev-parse --local-env-vars) ||
  fail "cannot list the git variables"

(
  # Word splitting is necessary: the value is a list of names.
  # shellcheck disable=SC2086
  unset $hook_variables
  # --force adds a tracked file that an ignore rule matches.
  cd "$work/tree" &&
    git init --quiet &&
    git add --all --force ||
    fail "cannot make the temporary repository"
  exec "$@"
)
