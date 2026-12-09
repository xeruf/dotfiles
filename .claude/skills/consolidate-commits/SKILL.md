---
name: consolidate-commits
description: Propose and carry out squashing a branch's history into fewer cohesive commits — fixups, follow-ups and reverts folded into the feature they belong to. Use when asked to consolidate, squash, tidy or clean up commits, or before a release cut.
---

# Consolidate commits

**Range**: since the last tag (`git describe --tags --abbrev=0`), force-push included; without a tag only `@{upstream}..HEAD`.
Wait for agents or sessions committing to this branch to finish first.

**Take it easy.** It's only history: the goal is no long fixup chains when someone looks back, not the fewest commits.
A few extra commits cost nothing; when a group needs conflict surgery, reordering or repeated rounds, leave it split.

## What merges

One commit per thing a user or maintainer would name as one change:
a feature with its fixups, follow-ups, tests and build fixes; two steps of one refactor, or a refactor and the feature it was for;
a change and its revert drop out, what the revert kept folds into where it belongs.
Read each member's body, not just its subject: a refinement that records a decision or pivot
(dropping or reshaping what the feature first did) stays its own commit, or anchors its own few follow-ups.
Aim for one commit per pivot, rarely more than two or three per feature.
A standalone fix or feature stays, even small and near related work, as do docs-only and release commits;
ask before touching merge commits or other authors' work.

Fold follow-ups up into their feature (`fixup`, as `--autosquash` does); reorder nothing else.
A fixup that shares a file with a commit it would jump past stays split, `CHANGELOG.md` and String Catalogs aside:
`comm -12 <(git show --name-only --format= <fixup> | sort) <(git diff --name-only <target> <fixup>~ | sort)`.
A merged commit's message follows the repo's convention, says what the change is as a whole, and keeps the members' body explanations that still hold.

## Proposal (show before rewriting)

For every squash candidate, give the new commit's message in bold with the squashed commit's `+added −removed`,
under it a code block with each commit to squash into it on its own line as `+a −r`, hash and message, aligned,
then a plain line on why they are one change.
Sort the candidates, in new order, under three confidence-tier headings:

- 🟢 **Clear**: one change by the rules above.
- 🟡 **Likely**: one change, with a judgment call (a revert dropping out, a fixup moved far, a link inferred from the diff);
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

1. `git tag consolidate-backup HEAD`.
2. `GIT_SEQUENCE_EDITOR="cp <todo>" git rebase -i <base>` with `pick`/`fixup` lines and `exec git commit --amend -F <msg>` after each group.
   For the rebase only, `.git/info/attributes` gets `CHANGELOG.md merge=union` and `*.xcstrings merge=xcstrings`
   (`git-merge-xcstrings --help` sets up the driver); remove both lines afterwards.
   Optional, if `git revise` is installed: `git revise -i -e <base>` does the same in memory with the messages in the todo,
   faster and without touching the worktree, but it runs no `exec`, uses no merge drivers and prompts on any conflict.
3. `git diff consolidate-backup HEAD` must be empty; drop duplicate changelog lines in the commit that first has them.
4. The tip has the old tree and needs no build; one compile with the fastest gate after a group a fixup jumped far past.
5. Force-push with `--force-with-lease` only if pushed commits changed and the user agreed;
   then delete the tag right away (the old tip stays in the branch's reflog).
