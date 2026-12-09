---
name: install-package
description: Check that a tool is available before suggesting it, install it once confirmed, and record it in instalee. Use whenever you are about to suggest installing a program, CLI or app, or the user asks whether something can be installed.
---

# Install a package

1. **Check before suggesting.** On macOS `brew info <name>` (`--cask` for apps); on Linux the system's repos
   (`pacman -Si` / `yay -Si` for the AUR, `apt-cache policy`), then language managers (`pipx`, `cargo`, `npm`) only as a fallback.
   Say where it comes from, its version, and whether it's already installed.
2. **Install only after the user confirms**, with the package manager the check found.
3. **Record it in instalee** (`~/IT/instalee`; `CLAUDE.md` and `README.md` there explain the layout):
   an empty `packages/<name>/<handler>` for each handler you verified it under (another name goes in the file),
   plus a line in the fitting `groups/` file. Don't run `instalee -x` to check it: it still calls the installer.
4. **Leave instalee uncommitted** and say so; the user commits several at once.
   Commit only when you added a batch, and then as one `packages:` commit.
