# Emacs as the control panel for Claude agents: handoff

State on 2026-12-22. Branch `emacs-agents` in `~/git/dotfiles`, on top of `master`
(`git log master..emacs-agents`), pushed to `origin/emacs-agents`, not merged and no PR.
SSH to GitHub fails from the agent sandbox; agents push over HTTPS with
`git -c credential.helper='!gh auth git-credential' push https://github.com/SimonUnge/dotfiles.git ...`.
`~/.emacs.d` is a symlink to this directory, so whatever is checked out here is live
after an Emacs restart.

## What it is

Claude sessions run in tmux panes (session `eero`, one window per task). Emacs, a daemon
with `emacsclient -t` frames inside tmux, watches them and talks to them. Nothing an
agent does ever waits for Emacs: every signal from the agents is a file Emacs reads when
it is free.

- **Dashboard**, `C-c a`, `lisp/su-agents.el`. Columns Status, Name, Repo, Ask. Claude
  sessions are grouped by how much they need you: Needs you (waiting, asks, new, then
  asked, newest first within each), Working, and Idle (newest first). An `asked` over a
  day old drops to Idle. Status is the state alone, no age. A session whose turn ended,
  or that is `background`, shows `working` while a subagent of its own is running or
  paused; one that is `waiting` or asked you something stays under Needs you. Running
  and paused subagents are indented under their session, whatever worktree they work
  in; finished ones are hidden, but kept in the model because review's `S` uses them to
  find a worktree's owner. Sessions idle over a day
  (`su-agents-stale-after`) are dimmed. Repo is the last part of the origin URL, read
  from the git config, so the clones `cloud-3`, `cloud-4` and every worktree say `cloud`.
  Status, Name and Repo are fitted to their longest cell and truncated with `…` (tabulated-list
  only truncates at the window edge). After the sessions, one group per worktree for
  cloud-scaffold services, simulated devices and shells, hidden by default and counted
  in the heading.
- **Review**, `r` on a dashboard row or `C-c r`, `lisp/su-review.el`. A Magit diff of a
  worktree against its merge-base with `origin/HEAD`, with GitHub-style local comments.
  `S` sends `/address-review <file> <worktree>` to the agent that owns the work.
- **tmux plumbing**, `lisp/su-tmux.el`. Async pane listing, jump, send (bracketed
  paste), live view (`capture-pane`), kill.

## Keys

Dashboard: `RET` jump to the pane (`prefix e` in tmux comes back), `v` view output, `s`
send a prompt, `r` review (on an orchestrator it asks "Review which PR:"), `k` kill,
`S`/`d`/`t` show services/devices/shells, `g` refresh, `?` help including the states.

Review buffer: `c` comment on the line (not `C`: Magit binds that on diff lines), `A`
reply, `R` resolve, `S` submit, `O` open the comments file. A comment is written in a
compose buffer: `C-c C-c` saves, `C-c C-k` cancels.

Mode line: `⚑N` agents blocked on you (`waiting` or `asks`), `✓N` results you have not
looked at (`new`). It leaves out `asked` on purpose, so ⚑ only counts what you have not
seen, even though the dashboard lists `asked` under Needs you.

## Where each piece of information comes from

| Information | Source |
|:-|:-|
| Panes, their commands, cwd, titles | `tmux list-panes -a`, async, only while the dashboard is visible |
| Stack service names | the `tee <logs>/<svc>.log` / `tail -F` child of each pane's shell (`ps --ppid`); the pane titles `bin/stack` sets get overwritten by zsh |
| A session's state, name, pane, session id | Claude's own registry `~/.claude/sessions/<pid>.json`: `status` busy/idle/waiting, `tmux` = `session:@win.%pane`. Only `kind: interactive`, pid alive |
| asks / new / done | idle sessions only. `asks` = one of the last 5 lines of the last assistant message in `~/.claude/projects/*/<session>.jsonl` ends in `?` or matches `su-agents--request-regexp`. `new` = finished after you last looked (jump, view, send, or a tmux client on that pane at a re-read while some session is unseen). Re-reads come on state changes and, through the tmux focus hooks, on every switch of window, pane or session; before those hooks, switching to a finished pane went unrecorded until the next state change. Seen times are in memory only |
| Subagents and their worktrees | the hook `claude/su-agent-status.sh` writes `~/.cache/su-agents/<pane>-<agent>.json`: start cwd root (isolation worktrees) plus the worktree of every Edit/Write. Records whose session is not the pane's current one are deleted |
| Subagent descriptions | `~/.claude/projects/*/<session>/subagents/agent-<id>.meta.json` |
| "PRs" for `r` on an orchestrator | every worktree a subagent edited files in, from the subagent transcripts (`grep` then `jq`, about 0.2 to 1s). Covers work from before the hook existed |

The registry beat the hook for session state in a direct test: after you approve a
permission prompt the hook still said waiting, after Esc it said working; the registry
was right both times. That is why the hook only records subagents now.

## Pieces outside this repository

- `~/.claude/settings.json` registers `$HOME/.emacs.d/claude/su-agent-status.sh` for
  `SubagentStart`, `SubagentStop`, `PostToolUse` (alongside the cmux-tui hooks, which
  were left alone).
- `~/.claude/skills/address-review` is a symlink to `claude/skills/address-review`.
- `~/.config/kiro-cli/emacs-mcp.py` (the `emacs` MCP server) has a 5s timeout on
  `emacsclient`, so a busy Emacs fails the agent's tool call instead of hanging it.
- `.tmux.conf` (in this repo): `set-clipboard on`, `extended-keys on`,
  `renumber-windows on` (window numbers in the dashboard's prompts shift; pane ids,
  which jump and send use, do not),
  `bind e` = back to the pane `@su-return` that `su-tmux-jump` saved, and hooks at
  index `[42]` on `session-window-changed`, `client-session-changed` and (window-level,
  `-gw`) `window-pane-changed` that write the time to `~/.cache/su-agents/focus`. Emacs
  watches that directory for `change`, so the hooks must write: a `touch` of an
  existing file is only an attribute change and goes unnoticed.
- Backups of the config before all this and of every `settings.json` version:
  `~/backups/emacs-config-2026-12-20/`.

On a new machine: recreate the skill symlink and the three hook entries.

## The review protocol

Comments live in `<git dir>/agent-review/<branch>.org` (`detached.org` on a detached
HEAD). The git dir is per worktree, so the file is never committed or in the diff. One
top-level heading per comment, states `OPEN`, `ADDRESSED`, `RESOLVED`, properties `ID`,
`PATH` (not `FILE`: Org reserves it), `SIDE`, `LINE`, `SHA`, `LINE_TEXT`. A comment follows
its line by text, nearest to the old line number, and is shown as outdated only when the
text is gone.

`/address-review` (`claude/skills/address-review/SKILL.md`): the receiving agent owns the
review and is the only writer of the comments file. It answers questions itself; change
requests go out as one fix round per worktree through its own flow (an orchestrator uses
ship-ticket's brief-check, implementer, verifier); only Simon sets `RESOLVED`. Tested with
a scratch orchestrator: it answered the question, delegated the change, and wrote all the
replies itself.

`S` picks the recipient: the dashboard row the review was opened from, then any Claude
in that worktree, then orchestrators of subagents the hook saw there. Sending to an agent
that is `waiting` asks first, because the Enter could answer its prompt.

## Known gaps, deliberately left

- `asks` is a heuristic: misses requests phrased as orders ("After applying, tell
  Sanchit ..."), and can flag rhetorical questions.
- Seen times reset on Emacs restart; anything finished before the restart counts as seen.
- Merge-base is computed when the review opens; after the agent rebases, reopen it.
- `git worktree remove` deletes that worktree's comments with its git dir.
- Concurrent hook writes for the same subagent can lose a root (read, modify, write).
- Only one comment's thread per overlay; several comments on a line are picked with a
  prompt.
- Untracked files are not in the review diff until `git add`ed.
- Not tested end to end: a subagent's permission prompt showing on its orchestrator's
  row; a hidden review buffer redrawing when shown (needs redisplay); an actual window
  switch marking a finished pane seen. The chain from a focus write to the client's pane
  being stamped seen was tested by hand (2026-12-23), with another session briefly set
  unseen so the re-read would record.
- Ideas not built: a one or two sentence description per session (first sentence of
  the last message, or a small model summary). `C-u C-c r` to review a range other than
  the merge-base.
- The layout by attention replaced grouping by worktree on 2026-12-22 (`10e6e20`), as
  a trial; reverting that commit brings the old layout back. The worktree name now only
  shows in stack group headings and in `r`'s PR prompt.
- A foreground subagent is `done` only when `SubagentStop` fires. If an interrupted one
  never gets it, its row stays `running`. Hiding subagents of idle sessions is no fix,
  since background subagents outlive their orchestrator's turn; a time limit would be.
- A background subagent's state comes from Claude's task notifications, not the hook
  (`su-agents--subagent-state`). `SubagentStop` fires when it pauses on background work
  of its own as when it finishes, and hook events can arrive after it: the tool that
  hands back its report fires `PostToolUse` after `SubagentStop`. An earlier rule that
  revived a `done` subagent on its next tool use left a finished one `running` forever
  for that reason, and was removed. Emacs reads the latest notification for the agent
  in the orchestrator's transcript (`grep` of the `<task-id>` and `<summary>` tags, again
  only when the transcript grows). "Is waiting on its own background work" is `paused`,
  or `running` once the agent's transcript was written over 5s after the hook's stop
  time; anything else, like "has finished", is `done`. The registry's `shell` status, a
  turn that ended with background work still running, shows as `background`.
- A paused subagent whose background work is killed and never resumes stays `paused`
  until its session ends.
- Old session-level records from the earlier hook (`141.json`, `4.json`, `5.json` in
  `~/.cache/su-agents/`) are left over; nothing reads them.

## Testing, and a trap

Tests were batch Emacs scripts against the live tmux server and a scratch repo with a
bare origin in `/tmp/su-test` (`make-repo.sh` rebuilds it), plus throwaway Claude
sessions in a scratch tmux session `su-test`, killed afterwards.

- Check keys with `(key-binding ...)` at the real buffer position, not only by calling
  commands. The `C` bug survived every function-level test.
- Late in the session, batch Emacs in the agent sandbox stopped receiving inotify events
  at all (bare `file-notify` test, any filesystem), while Simon's daemon received them
  normally (checked through the emacs MCP server). File-watch logic was then tested with
  synthetic events.
- The layout by attention was tested against the live dashboard through the emacs MCP
  server (`load-file`, then `su-agents--reread`), and the group ordering against
  synthetic session rows. In such a test, set seen times explicitly: anything that
  finished before the file was loaded counts as seen, so `asks` reads as `asked`.
- On 2026-12-22 Simon's daemon died during a `load-file` of `su-agents.el` through the
  emacs MCP server, with no core dump or journal entry. The same code then ran fine in a
  batch Emacs against the live tmux and registry (first render 0.01s, re-read 0.06s), so
  the cause is unknown. Simon's daemon is named `orchestrator` (`emacsclient -c -s
  orchestrator`); a plain `emacsclient` with no `-s` starts a stray default daemon
  through the alternate editor, which happened while checking. Prefer a batch Emacs for
  checking new code, and reload the daemon only once that passes.
- A review of the branch by a fresh agent found 15 issues; the important ones are fixed
  (commits `e7b28fe`, `bb9534a`), the rest are in the gaps above.

## Other config changes on the branch

`early-init.el` GC tuning; `custom.el` gitignored; Amazon Q files deleted; consult,
corfu (native TTY child frames, Emacs 31), savehist, clipetty; whitespace limited to
prog/org modes at 120 columns; `exec-path-from-shell` only for daemon/GUI; erl-find-source
bindings only when it loads; `magit-diff-refine-hunk 'all`. claude-code-ide moved to
`C-c A`; `C-c a` was already shadowing `org-agenda` before this work.

## Next steps

1. Use it for a while, then merge `emacs-agents` into `master`.
2. Optionally add one line to `~/git/workbench/agent-tooling/skills/orchestrator/SKILL.md`
   section 4: Simon's local review comments arrive as `/address-review`; triage them and
   run the fixes like any finding.
3. Delete `/tmp/su-test` and `/tmp/surev-test` when no longer needed.
