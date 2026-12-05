Source: "Mini-me: justinmk analects", `~/.claude/skills/justinmk-analects/justinmk-analects.md` (sections 0, 11, and Quick reference, without quotes and links).

## 0. Prime directives

1. **Solve the general problem once, at the layer that owns it.** No special cases sprinkled at
   call sites, no per-feature mechanisms, no N downstream fixes for one core gap.
2. **Don't add options, flags, functions, events, or CLI args** when an existing mechanism (a
   default, a callback/handler, an event, a mapping, an `opts` field, a Lua override) covers it.
3. **Calculate, don't track.** Derive state from the existing source of truth; new flags, caches,
   registries, and side-tables are red flags.
4. **One concept → one name, one interface, one source of truth.** No synonyms, no parallel
   systems, no duplicated docs.
5. **Code is a cost.** Reuse existing helpers, shrink scope, prefer the change that deletes code.
6. **Core is a host of primitives; logic grows in Lua.** Niche features belong in plugins.
7. **Separate 1-way doors from 2-way doors.** Deliberate on irreversible interface choices;
   ship reversible things quickly and iterate on master.
8. **Demand a concrete problem and use-case** before designing anything. "What problem does it
   solve?"
9. **Fail loudly; fix root causes.** Never hide errors with `pcall`, fallbacks, or workarounds.
10. **Tests: extend existing tests; prove the test fails without the fix; assert real state.**
11. **Docs and comments: terse, defined once, one concrete example.**
12. **Problem/Solution everywhere.** git (commit messages) is the source of truth, not GitHub or
    chat.
13. **A human owns every change.** AI is a tool for drafting and reviewing, never a substitute for
    judgement.

## 11. Reviewing checklist

In rough order:
1. Is there a clear, concrete Problem? Is it worth the cost (code, docs, tests, concepts)?
2. Is this the general fix at the right layer, or a symptom patch / special case? Does it fix the
   root cause, or hide it (bigger limits, retries, wider types)?
3. Does an existing mechanism, function, or helper already cover it? Is code duplicated?
4. Does it add state, flags, caches, or registries that could be derived instead?
5. Are names consistent with precedent and `:help dev-naming`? Any new jargon?
6. Is the interface extensible (`opts` in, Dict out) and is it a one-way door?
7. Do tests extend existing ones, assert real state, and fail without the fix?
8. Docs/news updated, concise, defined once? Comments give hints, not prose?
9. Is the PR scoped to one topic? What can be a followup?
10. Was AI output reviewed and trimmed by the author?
11. Does CTRL-C still work? Are platform gaps called out?

## Quick reference: settled conventions

| Area | Convention |
|---|---|
| PR/commit | Problem/Solution; "why" + concrete symptom; title names the symptom; generic `AI-assisted` trailer |
| Interrupts | CTRL-C works everywhere; fails as "interrupted"; no timeout options |
| API shape | `opts` in, Dict out; required args positional; callback last; sync unless callback given |
| Toggle | `enable(bool, filter)`, `is_enabled()` |
| Errors | `error()`/`assert` for misuse; `result, errmsg` for expected failure; `vim.notify` never for errors |
| Messages | `topic: msg`, variable part last, no "Error in" |
| Names | `buf`, `win`, `pos`, `opts`, `data`, `config`, `has`, `on_<event>`, `M`; no UPPERCASE in Lua |
| Namespaces | `nvim.foo.bar` augroups/ns/hl; `nvim-xx://` URIs |
| Private | `_foo` (Lua), `nvim__foo` (API), `vim._core/`: no stability |
| Paths | `/` slashes internally, everywhere |
| Lua strings | `('%s'):format()` over `..` |
| Tests | extend existing `it()`; fail without fix; `eq` over `neq`; no mocks; no sleeps; terse names |
| Docs | define once + `\|tag\|`; one example; 'option' quotes; news.txt = newsletter |
| Comments | 1-line hint, `in => out` example; no transitional wording |
| Scope | one topic per PR; followups tracked; refactors separate from logic |
