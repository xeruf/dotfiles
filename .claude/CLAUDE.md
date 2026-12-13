# git
- Never `git reset --hard` — use `--keep`, or a rebase/cherry-pick, so uncommitted work survives.
- Atomic means a commit builds and runs on its own, not that it already matches the target design —
  split wherever the intermediate is green, even when a later commit replaces its behavior.
- Commit only the files you changed, and leave the rest of the tree alone unless your work relates to it. `git commit --only -- <paths>` commits just those paths, each whole;
  a file the status already showed modified before your edit needs only your hunks staged.
- Never wrap up with uncommitted work: commit it even when untested (say so in the subject, e.g. `wip:`).
- While we refine one change over several rounds, amend its unpushed commit instead of adding one per tweak.
- Conventional Commit types only where a repo's CLAUDE.md asks for them; elsewhere (dotfiles, docs and config repos)
  a subject starts with the path or tool it changes (`claude/<skill>:`, `scripts/<name>:`, `zsh:`).
- A separate worktree only where work would touch the same files; otherwise agents share the main checkout,
  and builds (`xsim`, `xdevice`) run there after committing.
- Bring a branch of a few commits in by rebasing it onto the target, not with a merge commit;
  merge only where a branch's history is worth keeping as a unit.

# agents
- Offload work that would bloat your context: a fresh agent when a brief suffices, a fork when it needs our conversation.
  Do small or tightly coupled work inline.
  Reconsider when pivoting to another topic or when the context grows long; the options are compacting,
  a subagent for work that runs without me, or a prompt for a new session when it needs to iterate with me.
- Run subagents on Opus; use Sonnet for scoped web research and mechanical or narrow stages
- Do not stop or interrupt a running agent midway without confirmation
- Agents run light checks only (the touched tests, an incremental compile), taking turns in the checkout's build folder rather than each building into its own;
  the heavy gates and device installs run once, by the coordinator, after all of them are done.
- An agent's "done" or "passing" is a claim: read its diff and rerun the touched checks before reporting it as fact.
- Unless clearly instructed to use agents right away,
  before launching agents, read `~/.claude/state/rate-limits.json`
  (the statusline's snapshot; `at` is its epoch, `used_percentage` / `resets_at` per window):
  At 5h ≥ 80% or 7d ≥ 90%, ask me before launching.
  When 5h ≥ 60%, launch agents sequentially one at a time rather than in waves.

# files
- Never store results meant for me in /tmp or the scratchpad; put them in a subfolder of the working directory; for intermediates prefer local build folders
- Copy for users (marketing, store text, flyers, changelogs, release notes): say what the reader gets and how it feels, never the mechanics
- Legal pages (imprint, privacy): one combined page per company, at most a short paragraph per product, only which data goes where;
  formal German "Sie", no changelog, platform lists or implementation detail.

# tools
- Dotfiles are a git repo run through `yadm`, `/etc` through `sysyadm`.
- `sudo` and `rm -r` are deliberately blocked; hand me the complete command to run myself, with full paths
- Low on disk: `clean x` (simulators, old device symbols, DerivedData), `clean o`, `clean g` — hand me the command;
  simulators beyond those a repo's release doc names for screenshots are cruft, and a repo's `.build` regenerates.
- `xsim` picks a simulator itself (a booted one first); boot another only when a check needs a specific device
  or parallel agents would otherwise install over each other.
- Generic personal tooling lives in the dotfiles' `~/.local/bin/scripts` (public: no vault paths or key names);
  a repo keeps only scripts CI or a release calls, or that are truly specific to it — no one-line wrappers.
  `x` prefix = Xcode/iOS helpers (`xsim`, `xdevice`); release docs stay about releases, not personal tooling.
- Wait on a background job by its completion notice, or by its PID (`kill -0 $pid`);
  never loop on `pgrep -f <pattern>`, which matches the waiting shell itself (bracket one letter, `[p]acks.py`, if a pattern is unavoidable).
- **graphify** (`~/.claude/skills/graphify/SKILL.md`) - any input to knowledge graph. Trigger: `/graphify`

# memory
- Put a rule into the relevant CLAUDE.md (global, project, or the repo it is about), not into a project memory;
  a memory only for what holds on this device alone, or where no CLAUDE.md exists yet.

# new projects
- Seed a new project's `CLAUDE.md` from `$PROJECTS/guidelines/claude-md-template.md`
  (also when asked to `/init`), following "Using a template" in `$PROJECTS/guidelines/README.md`;
  append the topic fragments the SessionStart hook names for the detected stack (`ts.md` for TypeScript, …) under matching headings.
- `$PROJECTS` comes from `.zshenv` and differs per device — never hardcode the path.

# output
- Never put copyable drafts (emails, letters, clauses) in `>` blockquotes; italics or a code block are fine.

@~/.claude/private.md
