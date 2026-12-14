#!/bin/sh
# SessionStart hook: in a git project without a CLAUDE.md, point the agent at the seed template
# and at the topic fragments that match the project's stack.
# why: new projects should start from $PROJECTS/guidelines, not from scratch or bare /init output.
dir="${CLAUDE_PROJECT_DIR:-$PWD}"
guidelines="${PROJECTS:-$HOME/IT}/guidelines"
template="$guidelines/claude-md-template.md"

[ -f "$template" ] || exit 0
top=$(git -C "$dir" rev-parse --show-toplevel 2>/dev/null) || exit 0
[ "$top" = "$HOME" ] && exit 0
[ -f "$dir/CLAUDE.md" ] || [ -f "$top/CLAUDE.md" ] && exit 0

# fragment detection: `has <fragment> <marker-file>...` or `hasext <fragment> <glob>...`
# add one line per new $guidelines/<topic>.md
frags=""
add() { [ -f "$guidelines/$1" ] && frags="$frags $guidelines/$1"; }
has() { f=$1; shift; for m; do [ -e "$top/$m" ] && { add "$f"; return; }; done; }
hasext() { f=$1; shift; for g; do
  [ -n "$(find "$top" -name "$g" -not -path '*/node_modules/*' -not -path '*/.git/*' -print -quit 2>/dev/null)" ] && { add "$f"; return; }
done; }

has    ts.md tsconfig.json
hasext ts.md '*.ts' '*.tsx'
has    release-notes.md CHANGELOG.md

cat <<MSG
This project has no CLAUDE.md.
When asked to set one up (including /init), seed it from $template
per "Using a template" in $guidelines/README.md:
copy UNIVERSAL blocks verbatim, leave «bracketed» blocks until after the first implementation,
drop the leading HTML comment, and append topic fragments under matching headings.
MSG
if [ -n "$frags" ]; then
  echo "Fragments matching this project's stack — append these:"
  for f in $frags; do echo "  $f"; done | sort -u
else
  echo "No stack-specific fragment detected yet; check $guidelines/ for <topic>.md files once the stack is chosen."
fi
