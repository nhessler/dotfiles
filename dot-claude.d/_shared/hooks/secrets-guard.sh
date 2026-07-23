#!/bin/bash
# Claude Code PreToolUse hook: keeps Claude away from fish environment secrets.
#
# Register this on a matcher that covers Bash AND the file tools, e.g.
#   "matcher": "Bash|Read|Edit|Write|MultiEdit"
# so it guards BOTH shell access (cat/grep/source) and the Read/Edit/Write
# tools. Do NOT rely on permissions.deny globs alone — "**/secrets.fish" is a
# workspace-relative glob and does NOT match the absolute out-of-tree path
# ~/.local/state/nh/secrets.fish, so file-tool reads would slip through.
#
# Blocks:
#   - any Bash command or file-tool path referencing *secrets.fish*
#   - the revealing/mutating `nh secrets` subcommands (add/remove/edit/get)
# Allows:
#   - `nh secrets list` / `path` (names/paths only, never a value)
#
# Single-purpose on purpose: credential protection, distinct from bash-guard's
# path discipline. When we generalize to .env / private keys, extend here.
#
# Symlink to: ~/.claude/hooks/secrets-guard.sh

INPUT=$(cat)
COMMAND=$(echo "$INPUT" | jq -r '.tool_input.command // empty')
FILE_PATH=$(echo "$INPUT" | jq -r '.tool_input.file_path // empty')

# Guard 1a: file tools (Read/Edit/Write) — block by target path.
# Match "/secrets.fish" (a path segment) so the secrets STORE file is caught
# but the command implementation "_nh_secrets.fish" (preceded by "_") is not.
if echo "$FILE_PATH" | grep -qiE '/secrets\.fish'; then
  echo "Blocked: the fish secrets file is off-limits to Claude. Ask the user to run 'nh secrets' themselves." >&2
  exit 2
fi

# Guard 1b: Bash — block any command that names the secrets store file.
if echo "$COMMAND" | grep -qiE '/secrets\.fish'; then
  echo "Blocked: the fish secrets file is off-limits to Claude. Ask the user to run 'nh secrets' themselves." >&2
  exit 2
fi

# Guard 2: block revealing/mutating `nh secrets` subcommands (list/path/help are fine).
if echo "$COMMAND" | grep -qE '(^|[[:space:];])nh[[:space:]]+secrets[[:space:]]+(add|remove|rm|edit|get)([[:space:]]|$)'; then
  echo "Blocked: 'nh secrets add/remove/edit/get' is off-limits to Claude. Ask the user to run it. ('nh secrets list' is allowed.)" >&2
  exit 2
fi

exit 0
