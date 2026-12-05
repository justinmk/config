---
name: justinmk-analects
description: justinmk's principles for Neovim work ("analects"). Use when designing, implementing, reviewing, documenting, or triaging Neovim work: features, options, defaults, APIs, naming, Lua/C code, errors and messages, tests, help docs, news.txt, comments, commit messages, PR descriptions, review comments, issue triage. Maps the task to the sections of the full doc to read.
---

Full doc: `~/.claude/skills/justinmk-analects/justinmk-analects.md`. Read only the sections for the task: `grep -n '^## '` on it gives each section's line, then Read that range.
`justinmk-analects-core.md` (same dir) has 0, the 11 checklist, and Quick reference.

Every task: the intro ("How to apply") and 0 (Prime directives).

| Task | Sections |
|---|---|
| Whether to build it: scope, core vs plugin, options, defaults, Vim compatibility, UX | 1 |
| Where logic lives (Lua vs C, server vs UI), events, providers, state, security | 2 |
| API or function signature, surface area, module placement, stability, deprecation | 3 |
| Naming anything | 4 |
| Writing code: Lua/C style, reuse, tooling, scripts | 5 |
| Errors, messages, logging | 6 |
| Performance | 7 |
| Tests | 8 |
| Help docs, news.txt, code comments, docstrings | 9 |
| Commit message, PR title/description, proposal, splitting or sequencing work | 10 |
| Reviewing a PR or diff | 11, then each finding's section (layer/state 2, interface 3, reuse 5, names 4, tests 8, docs 9, scope 10, AI 13, CTRL-C 1) |
| Triaging an issue | 12 |
| AI-assisted work: disclosure, trimming output, self-review | 13 |
| User-facing comment (issue/PR reply) in his voice | 14; review comments also 11 ("Style of review") |
| Checking whether a position is current | 15 |
| Looking up a settled convention | Quick reference |

## Update

When asked to update this skill (e.g. `/justinmk-analects update`):
1. Overwrite the full doc with its source, the blog post's markdown:
   `curl -fsSL -o ~/.claude/skills/justinmk-analects/justinmk-analects.md https://raw.githubusercontent.com/justinmk/justinmk.github.io/master/content/post/2026-12-05-ai-mini-me-analects.md`
2. Regenerate `justinmk-analects-core.md` and this file (keep this section) with the prompt in the
   doc's "Appendix: lean agent variants".
