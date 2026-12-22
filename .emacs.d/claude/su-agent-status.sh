#!/bin/sh
# Claude Code hook: records each subagent for the Emacs agent dashboard
# (lisp/su-agents.el), as <pane>-<agent_id>.json.
#
# It only writes files. Emacs watches the directory and reads them when
# it is free, so a busy or hung Emacs can never block the agent.
#
# A session's own state comes from Claude's registry,
# ~/.claude/sessions/<pid>.json, which this hook does not duplicate.
# Subagents have no pane and no registry entry. They run in their
# session's process, so their hooks see its $TMUX_PANE. The record
# notes which worktree each works in: the cwd it started in (an
# isolation worktree), and the worktree of every file it edits (one it
# made itself with git worktree add). Directories it only cd's into do
# not count: reviewers and Explore agents visit worktrees they do not
# work in. The session id lets Emacs drop records of a pane's earlier
# sessions.
#
# Registered in ~/.claude/settings.json for SubagentStart, SubagentStop
# and PostToolUse.

[ -n "$TMUX_PANE" ] || exit 0

input=$(cat)
field() { printf '%s' "$input" | jq -r "$1"; }
agent=$(field '.agent_id // empty')
[ -n "$agent" ] || exit 0

dir="${XDG_CACHE_HOME:-$HOME/.cache}/su-agents"
file="$dir/${TMUX_PANE#%}-$agent.json"
event=$(field '.hook_event_name')
now=$(date +%s)
mkdir -p "$dir"

# write JQ-ARGS...: the input through jq into the record, atomically
write() {
  printf '%s' "$input" | jq -c "$@" > "$file.$$" && mv -f "$file.$$" "$file"
}

root_of() { git -C "$1" rev-parse --show-toplevel 2>/dev/null; }

# A subagent already running when this hook was installed has no
# SubagentStart record; its first event starts one
old=$(cat "$file" 2>/dev/null ||
      printf '%s' "$input" | jq -c --argjson time "$now" \
        '{agent: .agent_id, session: .session_id, type: .agent_type,
          state: "running", time: $time, start_root: "", roots: []}')

case "$event" in
  SubagentStart)
    write --argjson time "$now" --arg start_root "$(root_of "$(field '.cwd')")" \
      '{agent: .agent_id, session: .session_id, type: .agent_type,
        state: "running", time: $time, start_root: $start_root, roots: []}' ;;
  SubagentStop)
    write --argjson old "$old" --argjson time "$now" '$old + {state: "done", time: $time}' ;;
  PostToolUse)
    # SubagentStop also fires when a subagent's turn ends waiting on
    # background work of its own; when that wakes it, it runs again
    if [ "$(printf '%s' "$old" | jq -r .state)" = done ]; then
      write --argjson old "$old" --argjson time "$now" '$old + {state: "running", time: $time}'
      old=$(cat "$file")
    fi
    target=$(field 'select(.tool_name | test("^(Edit|Write|NotebookEdit)$"))
                    | .tool_input.file_path // .tool_input.notebook_path')
    [ -n "$target" ] || exit 0
    root=$(root_of "$(dirname "$target")")
    [ -n "$root" ] || exit 0
    printf '%s' "$old" | jq -e --arg root "$root" '.roots | index($root)' >/dev/null && exit 0
    write --argjson old "$old" --arg root "$root" '$old + {roots: ($old.roots + [$root])}' ;;
esac
exit 0
