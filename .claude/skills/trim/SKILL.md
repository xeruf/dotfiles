---
name: trim
description: Trim what a range of work added — docs, comments, tests and code that say or check the same thing twice, outgrew their purpose, or went stale. Use after landing a large branch, at a release cut, or when asked to trim, slim, tidy or simplify recent work.
---

# Trim

Content, not history: `consolidate-commits` reshapes commits, this reshapes what they added.
The goal is that a future reader meets each fact once, in the right place, at the length it deserves.

**Range**: given by the caller (a landed branch's commits), else since the last tag, else the unpushed commits.
Look only at what the range added or changed, and at the places that now repeat it.

**When**: worth it once the range adds roughly 400+ lines, or new docs, plans or test files;
below that, skip it unless asked. Callers (`land-branches`, a release cut) suggest it at that size and run it when the user agrees.

## What to trim

The repo's CLAUDE.md rules win where they're stricter; these are the defaults.

- **Docs**: one fact, one home. A rule restated in a second doc becomes a pointer or goes;
  a plan whose work shipped is deleted; prose that explains a single place in the code moves there as a comment or goes;
  history ("used to", "was changed because") leaves docs and comments for the commit messages.
  Keep each doc's scope line true.
- **Comments**: only non-obvious constraints and the why of side effects.
  Cut ones that narrate the code, repeat the name, or describe how it got here.
- **Tests**: behavior, not implementation. Merge tests that differ only in data into one table-driven test,
  drop ones a sibling already covers, loosen expectations pinned to incidental detail (exact wording, ordering that doesn't matter, fixture dates).
  Never drop the only test of a behavior; a fix keeps its regression test.
- **Code**: run the `simplify` skill on the range for reuse, dead code, needless indirection and over-general helpers.
- **Changelog**: user-observable lines only, one per piece of work, per the repo's release rules.

## Steps

1. `git diff --stat <base>..HEAD`; read the added docs, comments and tests first, they bloat most.
2. Show a short proposal: per file, what goes or merges and roughly `−lines`; anything that changes behavior is out of scope.
   Proceed right away unless a cut removes a test or a doc rule the user wrote.
3. Apply in small commits by kind (`docs:`, `test:`, `refactor:`), each green per the repo's gates (the touched tests, the build for code).
4. Report the net lines removed per kind and what was kept on purpose.
