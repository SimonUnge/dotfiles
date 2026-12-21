#!/bin/sh
# Claude Code hook: records agent state for the Emacs agent dashboard
# (lisp/su-agents.el), as JSON files keyed by tmux pane.
#
# It only writes files. Emacs watches the directory and reads them when
# it is free, so a busy or hung Emacs can never block the agent.
#
# <pane>.json is the session's own state. Subagents run in the same
# process, so their hooks see the same $TMUX_PANE; each one gets
# <pane>-<agent_id>.json instead, recording which worktree it works in:
# the cwd it started in (an isolation worktree), and the worktree of
# every file it edits or directory it cd's into (one it made itself
# with git worktree add).
#
# Registered in ~/.claude/settings.json for SessionStart, UserPromptSubmit,
# PermissionRequest (which AskUserQuestion also raises), PostToolUse, Stop,
# StopFailure, SessionEnd, SubagentStart and SubagentStop.

[ -n "$TMUX_PANE" ] || exit 0

dir="${XDG_CACHE_HOME:-$HOME/.cache}/su-agents"
pane="${TMUX_PANE#%}"
input=$(cat)
field() { printf '%s' "$input" | jq -r "$1"; }
event=$(field '.hook_event_name')
agent=$(field '.agent_id // empty')
now=$(date +%s)
mkdir -p "$dir"

# write FILE JQ-ARGS...: the input through jq into FILE, atomically
write() {
  file=$1; shift
  printf '%s' "$input" | jq -c "$@" > "$file.$$" && mv -f "$file.$$" "$file"
}

root_of() { git -C "$1" rev-parse --show-toplevel 2>/dev/null; }

if [ -n "$agent" ]; then
  file="$dir/$pane-$agent.json"
  # A subagent already running when this hook was installed has no
  # SubagentStart record; its first event starts one
  old=$(cat "$file" 2>/dev/null ||
        printf '%s' "$input" | jq -c --arg pane "$TMUX_PANE" --argjson time "$now" \
          '{pane: $pane, agent: .agent_id, type: .agent_type, state: "running",
            time: $time, start_root: "", roots: []}')
  case "$event" in
    SubagentStart)
      write "$file" --arg pane "$TMUX_PANE" --argjson time "$now" \
            --arg start_root "$(root_of "$(field '.cwd')")" \
        '{pane: $pane, agent: .agent_id, type: .agent_type, state: "running",
          time: $time, start_root: $start_root, roots: []}' ;;
    SubagentStop)
      write "$file" --argjson old "$old" --argjson time "$now" \
        '$old + {state: "done", time: $time,
                 summary: (.last_assistant_message // "" | split("\n")[0] | .[0:200])}' ;;
    PostToolUse)
      target=$(field 'if (.tool_name | test("^(Edit|Write|NotebookEdit)$"))
                      then (.tool_input.file_path // .tool_input.notebook_path)
                      else (.tool_input.command // ""
                            | capture("^\\s*(?:cd|git -C)\\s+[\"'\'']?(?<d>[^ \"'\'';&|]+)").d // empty)
                      end')
      [ -n "$target" ] || exit 0
      [ -d "$target" ] || target=$(dirname "$target")
      root=$(root_of "$target")
      [ -n "$root" ] || exit 0
      printf '%s' "$old" | jq -e --arg root "$root" '.roots // [] | index($root)' >/dev/null && exit 0
      write "$file" --argjson old "$old" --arg root "$root" \
        '$old + {roots: (($old.roots // []) + [$root])}' ;;
  esac
  exit 0
fi

file="$dir/$pane.json"
case "$event" in
  SessionEnd)                     rm -f "$file" "$dir/$pane"-*.json; exit 0 ;;
  UserPromptSubmit|PostToolUse)   state=working ;;
  PermissionRequest)              state=waiting ;;
  Stop|SessionStart)              state=done ;;
  StopFailure)                    state=error ;;
  *)                              exit 0 ;;
esac

write "$file" --arg pane "$TMUX_PANE" --arg state "$state" --argjson time "$now" \
  '{pane: $pane, state: $state, time: $time, event: .hook_event_name,
    session: .session_id, cwd: .cwd, tool: .tool_name}'
exit 0
