---
name: consolidate-commits
description: Propose and carry out squashing a branch's history into fewer cohesive commits — fixups, follow-ups and reverts folded into the feature they belong to. Use when asked to consolidate, squash, tidy or clean up commits, or before a release cut.
---

# Consolidate commits

**Range**: since the last tag (`git describe --tags --abbrev=0`), force-push included; without a tag only `@{upstream}..HEAD`.
Wait for agents or sessions committing to this branch to finish first.

## What merges

One commit per thing a user or maintainer would name as one change:
a feature with its fixups, follow-ups, tests and build fixes; two steps of one refactor, or a refactor and the feature it was for;
a change and its revert drop out, what the revert kept folds into where it belongs.
In a long chain, a refinement that records a decision or pivot (dropping or reshaping what the feature first did, for a reason worth finding in `git log`)
stays its own commit, or anchors a smaller group of its own follow-ups; only mechanical fixups fold into the feature.
A standalone fix or feature stays, even small and near related work, as do docs-only and release commits;
ask before touching merge commits or other authors' work.

A merged commit sits at its **last** member's position, earlier only when nothing in between depends on it.
Its message follows the repo's convention, says what the change is as a whole, and keeps the members' body explanations that still hold.

## Proposal (show before rewriting)

For every squash candidate, give the new commit's message in bold with the squashed commit's `+added −removed`,
under it a code block with each commit to squash into it on its own line as `+a −r`, hash and message, aligned,
then a plain line on why they are one change.
Sort the candidates, in new order, under three confidence-tier headings:

- 🟢 **Clear**: one change by the rules above.
- 🟡 **Likely**: one change, with a judgment call (a revert dropping out, a group moved earlier, a link inferred from the diff);
  the why line names it.
- ⚪ **Possible**: related work that could stand alone; applied only if the user picks it.

~~~markdown
### 🟢 Clear
**feat: subscribe to any number of calendars, right in Dates** `+212 −31`
```
+120  −4  1b26274b feat: subscribe to any calendar in Dates
 +85 −25  c12cb67b feat: keep several calendar subscriptions per account
  +7  −2  14edab58 feat: calendars show their host, and the link field clears and adds with icons
```
The first adds one subscription, the later ones allow several and show each one's host.
~~~

End with `Clear: 58 → 44; with Likely: → 38; with Possible: → 35.`
A plain yes applies Clear and Likely.

## Rewrite

1. `git branch backup/consolidate-<date> HEAD`.
2. Cherry-pick from the base in the new order, `--no-commit` per group, then one commit (first member's author and date).
   Resolve generated files (String Catalogs, lockfiles) by key or regeneration.
3. `git diff backup/consolidate-<date> HEAD` must be empty.
4. Build and run the touched tests on each merged commit in a scratch worktree, under the repo's resource rules.
5. Force-push with `--force-with-lease` only if pushed commits changed and the user agreed; then delete the backup.
