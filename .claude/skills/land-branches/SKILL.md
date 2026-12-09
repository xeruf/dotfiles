---
name: land-branches
description: Land the claude/* branches cloud sessions left behind — rebase or merge each onto main, verify it fully, delete it, continue what looks unfinished, and prepare the release. Use after remote work, or when asked to merge in, verify and clear the feature branches.
---

# Land branches

**Range**: every `origin/claude/*` branch not yet in main (`git fetch --prune` first).
Wait for sessions still committing to one of them to finish.

## Rules

- **Rebase** onto main by default, folding obvious fixups into their feature on the way;
  any regrouping that needs judgment waits for `consolidate-commits` at the release cut.
  **Merge commit** instead where rebasing is harder than it's worth, such as several commits conflicting in turn.
- **Verify fully**, per the repo's CLAUDE.md: its build gates, the tests the branch touches, and its runtime/visual check (e.g. the `verify` skill).
  Cloud sessions usually can't build or see the app, so their "tested" claims count for nothing.
- **A failing branch** gets fixed on the branch when the cause is clear and small, then lands;
  otherwise it stays unmerged and undeleted, and the report names why.
- **Delete** the remote branch and any local worktree or branch of it as soon as it is in main, whether or not main is pushed.
- **Never push main**: that happens when the user confirms the release.
- **Unfinished work** is a judgment call, not a checklist: the last commit messages, a `docs/plans/` file the branch added,
  the PR description (`gh pr list --head <branch>`), and a quick look at the diff and the running app.
  Cloud agents miss the bigger picture: a screen half-wired, a sibling screen left behind, docs or tests out of step.
  Continue what is clearly in scope; what needs a product decision goes to the report.
- **Agents** where a task stands on its own, e.g. a branch with open work and conflicts, finished and brought up to main for a smooth landing.

## Proposal (show, then act)

One line per branch: name, commit count, rebase or merge, and a one-clause summary of what it does.
Proceed right away; stop only for a branch that would rewrite or discard someone else's work.

## Steps

1. Fetch, list the branches with `git log main..origin/<b>`, show the proposal.
2. Per branch, in whatever order lands most smoothly: rebase/merge, verify, fix or set aside, land on main, delete branch and worktree.
3. Continue the unfinished work found, each as its own atomic commits, verified like a branch.
4. Trim: where what landed adds roughly 400+ lines or new docs, plans or test files, offer the `trim` skill on it
   (or on everything since the last tag, if a release follows); run it once the user agrees.
5. Release prep: revise `## Unreleased` in `CHANGELOG.md` against what landed (user-observable only, per the repo's release doc),
   and propose a version by its rules, without bumping it.
6. Report, release-ready:
   - one line per branch: landed (rebased/merged), fixed and landed, or left, and why;
   - what was continued, what was trimmed, and what was found but left for a decision;
   - the revised changelog section and the proposed version with its reason;
   - what still needs the user's eyes or a real device.
