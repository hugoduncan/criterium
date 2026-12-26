# 005 — Implementation log

- EVIDENCE_OBLIGATION (due: design): show that an empty clj-kondo cache, a filled local cache and the CI cache give the same lint result. Source: scope review of 2026-12-26; requirements.md, acceptance criterion 5.
- EVIDENCE_OBLIGATION (due: design): show the effect of `bb-task-lib` in the `:deps` of `bb.edn` on the other `bb` tasks, including offline use. Source: scope review of 2026-12-26; requirements.md, R13.
- EVIDENCE_OBLIGATION (due: design): show that lint in both workflows gives the result of the clj-kondo imports in git, also when a workflow step generates imports that git does not contain. Source: requirements review of 2026-12-26; requirements.md, Goal and R8; `tests.yml` step "cache clj-kondo configs", `release.yml` step "Cache clj-kondo configs".
- EVIDENCE_OBLIGATION MET: show that an empty clj-kondo cache, a filled local cache and the CI cache give the same lint result. Evidence: design.md, concept 4 and "Evidence", "Cache".
- EVIDENCE_OBLIGATION MET: show the effect of `bb-task-lib` in the `:deps` of `bb.edn` on the other `bb` tasks, including offline use. Evidence: design.md, "Evidence", "`bb-task-lib` in `:deps`" and "Hook variables"; "Trade-offs".
- EVIDENCE_OBLIGATION MET: show that lint in both workflows gives the result of the clj-kondo imports in git, also when a workflow step generates imports that git does not contain. Evidence: design.md, concepts 4 and 7 and "Evidence", "Imports".
- Architecture review of 2026-12-26: added 1 new design step. `ramora/META.md` and `doc/architecture.md` do not exist; the review used `AGENTS.md`, `.claude/CLAUDE.md` ("Architecture", "Development Notes"), `tests.edn`, `build/`, the workflows and `bb-task-lib` at `cc0a059`.
