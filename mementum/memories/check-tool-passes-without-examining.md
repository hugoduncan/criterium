❌ Exit status 0 from a check tool does not show that it examined the files.

Task 005 found these silent passes:

- `bb fmt check` always passed. It used the default paths `src` and `test` at the repository root, which do not exist. The `bb-task-lib` tasks also exit with 0 when they have no paths.
- `lychee` reads a file name with `*`, `?` or `[` as a glob pattern, and one that starts with `https:` as a URL. It skips a file that is not valid UTF-8. The trials gave only a warning and exit status 0.

The `lychee` cases stayed hidden through acceptance and a CI run with planted defects, because those defects were in usual files. A later review found them (`63feee9`).

🔁 For a new check or check tool:

1. Get the files from git and give them as explicit arguments. Fail if the set is empty.
2. Put a defect in each area and in unusual inputs: a hidden file, a new directory, a glob character in the name, invalid UTF-8. The check must fail and name the file.
3. If the tool skips an input, fail before it starts, as `build.checks/document-set` does.
