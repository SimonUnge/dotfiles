#!/bin/sh
# Claude Code hook: records this session's state for the Emacs agent
# dashboard (lisp/su-agents.el), one JSON file per tmux pane.
#
# It only writes a file. Emacs watches the directory and reads the file
# when it is free, so a busy or hung Emacs can never block the agent.
#
# Registered in ~/.claude/settings.json for SessionStart, UserPromptSubmit,
# PermissionRequest (which AskUserQuestion also raises), PostToolUse, Stop,
# StopFailure and SessionEnd.

[ -n "$TMUX_PANE" ] || exit 0

dir="${XDG_CACHE_HOME:-$HOME/.cache}/su-agents"
file="$dir/${TMUX_PANE#%}.json"
input=$(cat)
event=$(printf '%s' "$input" | jq -r '.hook_event_name')

case "$event" in
  SessionEnd)                     rm -f "$file"; exit 0 ;;
  UserPromptSubmit|PostToolUse)   state=working ;;
  PermissionRequest)              state=waiting ;;
  Stop|SessionStart)              state=done ;;
  StopFailure)                    state=error ;;
  *)                              exit 0 ;;
esac

mkdir -p "$dir"
tmp="$file.$$"
printf '%s' "$input" |
  jq -c --arg pane "$TMUX_PANE" --arg state "$state" --argjson time "$(date +%s)" \
     '{pane: $pane, state: $state, time: $time, event: .hook_event_name,
       session: .session_id, cwd: .cwd, tool: .tool_name}' > "$tmp" &&
  mv -f "$tmp" "$file"
exit 0
