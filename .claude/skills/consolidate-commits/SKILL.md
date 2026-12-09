---
name: consolidate-commits
description: Propose and carry out squashing a branch's history into fewer cohesive commits — fixups, follow-ups and reverts folded into the feature they belong to. Use when asked to consolidate, squash, tidy or clean up commits, or before a release cut.
---

# Consolidate commits

## Range

- Since the last tag (`git describe --tags --abbrev=0`) up to `HEAD`: the history after a release is the user's to reshape, force-push included.
- No tag: only the unpushed commits (`@{upstream}..HEAD`); pushed history stays.
- Wait for running agents or sessions that commit to this branch to finish first; never rewrite under them.

## What merges

One commit per thing a user or maintainer would name as one change:

- A feature with its fixups, wording and layout follow-ups, its tests and its build fixes (an Android or CI fix for it).
- A change and its revert: both drop out; what the revert kept folds into the commit it belongs to.
- Two steps of one refactor, or a refactor and the feature it was made for.

What stays its own commit:

- A fix or feature that stands alone, even if small and near related work.
- Commits from someone else's topic that just sit between, docs-only commits, release commits.
- Merge commits and anything whose author isn't the user or an agent of theirs: ask first.

A merged commit sits at the position of its **last** member, so everything it depends on is already below it;
move it earlier only when nothing in between depends on it.
Its message follows the repo's convention (Conventional Commits, product wording for `feat`/`fix`),
says what the change is as a whole, not its history, and keeps the members' body explanations that still hold.

## Proposal (show before rewriting)

Only merged commits, sorted into three tiers by confidence; within a tier, in new order; under each group, its members:

- **Clear**: fixups, follow-ups, tests or build fixes of a feature from the same range, so one change by the rules above.
- **Likely**: one change by the rules, but with a judgment call: a revert dropping out, a commit moved earlier,
  a member whose link to the feature you inferred from its diff rather than its message.
- **Possible**: related work that could stand alone (two features reshaping one screen, sibling features of one area);
  proposed, never applied unless the user picks it.

```
Clear
feat: subscribe to any number of calendars, right in Dates
  1b26274b feat: subscribe to any calendar in Dates
  c12cb67b feat: keep several calendar subscriptions per account
  14edab58 feat: calendars show their host, and the link field clears and adds with icons
```

Under every group, one sentence on why its members are one change (what the later ones do to the first);
for Likely and Possible, also the judgment call.Then one line per tier boundary: `Clear: 58 → 44; with Likely: → 38; with Possible: → 35.`
Rewrite only the tiers the user agrees to; Clear and Likely by default when they just say yes.

## Rewrite

1. `git branch backup/consolidate-<date> HEAD`.
2. Rebuild from the range's base by cherry-picking in the new order,
   `--no-commit` for each group's members, then one commit with the new message (keep the original author and the first member's date).
   Resolve conflicts in generated files (String Catalogs, lockfiles) by key or by regenerating, not by hand-merging text.
3. `git diff backup/consolidate-<date> HEAD` must be empty: same tree, only the history changed.
4. Check every merged commit is green on its own (`git checkout <sha>` in a scratch worktree, the repo's build gate and touched tests);
   unchanged commits keep their diff and need no rebuild. Follow the repo's resource rules (low priority, no simulator) if it has them.
5. Force-push with `--force-with-lease` only when the range includes pushed commits and the user said so;
   delete the backup branch once the push is confirmed.
