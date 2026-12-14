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
Read each member's body, not just its subject: a pivot (dropping, cutting back or reshaping what the feature first did; its `−` count is the tell)
stays its own commit, or anchors its own few follow-ups.
A refinement that only adds is no pivot, however much reasoning it carries: it folds in, its reasoning into the body.
Aim for one commit per pivot, rarely more than two or three per candidate (one feature's run of commits; other candidates don't count).
A standalone fix or feature stays, even small and near related work, as do docs-only and release commits;
ask before touching merge commits or other authors' work.

Fold follow-ups up into their feature (`fixup`, as `--autosquash` does); reorder nothing else.
A fixup that shares a file with a commit it would jump past stays split, `CHANGELOG.md` and String Catalogs aside:
`comm -12 <(git show --name-only --format= <fixup> | sort) <(git diff --name-only <target> <fixup>~ | sort)`.
A merged commit's message follows the repo's convention, says what the change is as a whole, and keeps the members' body explanations that still hold.

## What splits

A quick look, not an audit: only a commit whose size or file list doesn't fit its subject gets a glance at its hunks.
Unrelated work bundled in gets split off, a piece of a later or earlier change shifts into the commit it belongs to,
only where it falls apart cleanly (whole files or self-contained hunks) and each part still builds; otherwise leave it.

## Proposal (show before rewriting)

For every candidate, each new commit's message in bold with its `+added −removed`,
under it a code block with each commit squashed into it on its own line as `+a −r`, hash and message, aligned;
after the candidate's last new commit, one plain line on why they group this way.
Sort the candidates, in new order, under three confidence-tier headings:

- 🟢 **Clear**: one change by the rules above, whose follow-ups only correct or finish the target's own work:
  a wording, a missed spot, a doc or changelog line, the other half of a pair the target already names.
  A group is no more than Likely when a member's subject states a rule of its own rather than mending the target's,
  when it takes part of a run whose other members stay split (one platform's half folded, the other's left out),
  or when a later commit outside the group undoes or reshapes what a member added (a limit added, then dropped).
- 🟡 **Likely**: one change, with a judgment call (a revert dropping out, a fixup moved far, a link inferred from the diff);
  the why line names it.
- ⚪ **Possible**: related work that could stand alone; applied only if the user picks it.

A split or shift goes into the tier its confidence earns as ✂️ and the commit's message,
with each part's message, files and `+a −r` in the code block and where it lands.

~~~markdown
### 🟢 Clear
**feat: A** `+60 −5`
```
+50 −0  aaaaaaa feat: A
+10 −5  bbbbbbb fix: A
```
**feat: A reshaped** `+8 −6`
```
 +8 −6  ccccccc feat: A reshaped
```
Why these group this way.
~~~

End with `Clear: 58 → 44; with Likely: → 38; with Possible: → 35.`
A plain yes applies Clear and Likely.

## Rewrite

1. `git tag consolidate-backup HEAD`.
2. `GIT_SEQUENCE_EDITOR="cp <todo>" git rebase -i <base>` with `pick`/`fixup` lines and `exec git commit --amend -F <msg>` after each group.
   For the rebase only, `.git/info/attributes` gets `CHANGELOG.md merge=union` and `*.xcstrings merge=xcstrings`
   (`git-merge-xcstrings --help` sets up the driver); remove both lines afterwards.
   A split stops on `edit`: `git reset HEAD~`, then commit the parts by path or hunk; a shift is a split whose part is a `fixup`.
   Optional, if `git revise` is installed: `git revise -i -e <base>` does the same in memory with the messages in the todo,
   faster and without touching the worktree, but it runs no `exec`, uses no merge drivers and prompts on any conflict.
3. `git diff consolidate-backup HEAD` must be empty; drop duplicate changelog lines in the commit that first has them.
4. The tip has the old tree and needs no build; one compile with the fastest gate after a group a fixup jumped far past.
5. Force-push with `--force-with-lease` only if pushed commits changed and the user agreed;
   then delete the tag right away (the old tip stays in the branch's reflog).
