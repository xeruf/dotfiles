# git
- Never `git reset --hard` — use `--keep`, or a rebase/cherry-pick, so uncommitted work survives.
- Atomic means a commit builds and runs on its own, not that it already matches the target design —
  split wherever the intermediate is green, even when a later commit replaces its behavior.
- Commit only the files you changed, and leave the rest of the tree alone unless your work relates to it. `git commit --only -- <paths>` commits just those paths.

# agents
- Offload work that would bloat your context: a fresh agent when a brief suffices, a fork when it needs our conversation.
  Do small or tightly coupled work inline.
- Run subagents on Opus; use Sonnet for scoped web research and mechanical or narrow stages
- Do not stop or interrupt a running agent midway without confirmation
- Unless clearly instructed to use agents right away,
  before launching agents, read `~/.claude/state/rate-limits.json`
  (the statusline's snapshot; `at` is its epoch, `used_percentage` / `resets_at` per window):
  At 5h ≥ 80% or 7d ≥ 90%, ask me before launching.
  When 5h ≥ 60%, launch agents sequentially one at a time rather than in waves.

# files
- Never store results meant for me in /tmp or the scratchpad; put them in a subfolder of the working directory; for intermediates prefer local build folders
- Copy for users (marketing, store text, flyers, changelogs, release notes): say what the reader gets and how it feels, never the mechanics

# tools
- `sudo` and `rm -r` are deliberately blocked; hand me the complete command to run myself, with full paths
- Low on disk: `clean x` (simulators, old device symbols, DerivedData), `clean o`, `clean g` — hand me the command;
  simulators beyond those a repo's release doc names for screenshots are cruft, and a repo's `.build` regenerates.
- **graphify** (`~/.claude/skills/graphify/SKILL.md`) - any input to knowledge graph. Trigger: `/graphify`
