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
- **Restore after a reboot**, `R` in the dashboard, `lisp/su-agents-restore.el`. See
  the section below.

## Pull requests that need you (a trial, commit of its own)

`lisp/su-agents-prs.el`, ideas taken from eero-inc/pr-radar and cut down to one
question: which pull requests need Simon now. Its own buffer, `C-c p` (`*pull
requests*`: Why, Repo, PR, Title, Who, Age), independent of the agent dashboard. At
first the rows were in the dashboard, which pushed the sessions halfway down; then one
summary line there; Simon decided the agent view should not show PRs at all. In
`eero-inc`, two groups with counts in their headings:

- **To review** (first, as it is short and urgent): `review`, asked of you personally
  (`user-review-requested:@me`), `overdue` after one working day (weekend hours do not
  count) since the latest request to you; `mentioned`, someone else's that mentions you.
- **Yours**: every open one, drafts too (up to 100), so their number stays in sight;
  Simon wants to avoid owning 40+. One reason each, the first that holds: `draft` (or
  `stale` if idle 30 days), `changes`, `ci failed`, `conflicts`, `merge` (approved,
  mergeable, checks passed or none), `stale`, `waiting`. Approved is read from
  `latestReviews`, not `reviewDecision`, which is empty in repos that require no review
  (smithy-apis#787). On 2026-12-27: 27 open, 15 waiting, 6 drafts, 4 ci failed, 1
  conflicts, 1 merge.

One `gh api graphql` query with three searches (`mine`, `review`, `mentioned`), each
reading only the fields it needs, in the background every 5 minutes
and on `g` in the buffer. `RET` copies the link and shows it in the echo area, where
iTerm2 opens it on Cmd-click (Cmd+Option-click if tmux or Emacs takes the mouse);
Emacs runs in a terminal on the dev box and cannot open the laptop's browser itself.
`m` hides a PR until its `updatedAt` changes (in memory only). `d` dismisses one for
good, "a reviewer, but I do not care": it stays hidden when the PR changes and across
restarts, kept in `~/.local/state/su-agents/prs-dismissed.json`, and is dropped from
that file once no fetch finds it (closed or merged), so one asked of you again later
comes back. The mode line counts both. `D` lists them too, dimmed and marked
`hidden` or `dismissed` (headings still count only the others), and `m` or `d` on one
brings it back; `U` brings them all back.

### Reviewing one: `r` yourself, `c` with Claude, then `P`

Idea from pr-radar: Claude reviews headless with read-only tools and an output
contract, you see every comment, and only you post, as one review. Both keys land in
the same su-review buffer on the PR's review worktree `~/git/reviews/<repo>-<n>`, so
Claude's findings and your own comments sit side by side and `P` posts them together.

**`r`** on any PR opens su-review on its review worktree, for Simon to review it
himself (`c` on a line comments, `P` posts), with or without a Claude review. The
worktree is made and moved by the same shell command `c` uses up to Claude,
`su-agents-prs--checkout-command` (fetch the head as `refs/su-reviews/<n>` and the
default branch, detached checkout or `git worktree add --detach`, write `pr-url`); `c`
types it into its tmux window followed by the Claude part, `r` runs it as an Emacs
process (`sh -c`) with a sentinel, so Emacs never waits for a checkout of cloud that
takes tens of seconds. What `r` does:

- No worktree: "Preparing review of repo#n...", the command in the background, then
  su-review in the window that was selected when `r` was pressed, if that window is
  still live in the selected frame; otherwise only "Review of repo#n ready; r on it in
  C-c p opens it". `r` again meanwhile says it is still preparing.
- A worktree at the PR's head (`headRefOid`, now read by the fetch query, against the
  worktree's HEAD): opens at once, no network.
- A worktree behind the head and clean (`git status --porcelain` empty, untracked
  files count): moved to the head in the background as above, then opened. A fetch is
  network, so it is only done when the head moved.
- Behind the head with local changes: they are not touched; the review opens at its
  commit and the message says it was left there, not moved to the head. Decided so
  because a detached checkout would carry the changes onto the new head or refuse,
  and either would surprise; commit or stash them and `r` again to move it. (`c` still
  checks out regardless, as before.)
- No clone: the `user-error` "No clone of eero-inc/<repo> in ~/git/<repo>". A failed
  fetch or checkout (no such PR, origin unreachable): "Could not prepare the review of
  repo#n: " and git's own text; nothing is made.

The head in the row is from the last fetch, up to 5 minutes old; `g` first if the PR
was just pushed.

1. **`c`** on a PR (`C-u c` asks for low, medium, high, xhigh or max; the skill keeps
   max for an explicit ask, which picking it is; without, `/code-review` reuses the
   level used last) opens a tmux window `review-<n>` in the tmux session the frame
   shows. The window's shell fetches the PR head from your `~/git/<repo>` clone as
   `refs/su-reviews/<n>` (a ref no branch uses, so the main clone's branch never moves
   under an agent) plus origin's default branch (so the review diff's merge-base is
   current), checks it out detached in `~/git/reviews/<repo>-<n>` (made the first time,
   moved to the new head after), writes the PR URL to `<git dir>/agent-review/pr-url`
   (all of this is `su-agents-prs--checkout-command`, shared with `r`), and runs
   `claude -p` there. Emacs never waits. The window shows no progress while
   Claude runs (`-p` prints only at the end), and the agent dashboard does not list it:
   it reads only interactive sessions.
2. Claude's prompt (`su-agents-prs--review-prompt`): run the code-review skill on the
   URL at the level, every step and subagent, post nothing, change nothing, then make
   the final reply one JSON object, `{"summary": ..., "findings": [{"id", "severity",
   "path", "side" (RIGHT/LEFT), "line", "start_line", "title", "body",
   "suggested_comment"}]}`. The shell redirects Claude's `--output-format json` result
   to `<git dir>/agent-review/result.json`, then always runs
   `emacsclient -s orchestrator -e '(su-agents-prs-review-done "<worktree>")'`.
3. Its tools: `--permission-mode dontAsk` (anything not listed is denied, never asked;
   Simon's default mode is `auto`, which would otherwise let a classifier approve
   more), `--strict-mcp-config` (no MCP servers, so no GitHub MCP), `--tools
   Read,Grep,Glob,Bash,Skill,Agent` (no Write, Edit or WebFetch at all), and
   `--allowedTools Read Grep Glob Skill Agent` plus Bash only as `git diff/log/show/
   status/blame/merge-base/rev-parse/ls-files/grep *`, `gh pr view *`, `gh pr diff *`,
   `gh search *`, `grep/head/tail/wc/sort *` (`su-agents-prs--review-tools`). Not
   `gh api`, which can post; the review asks for it and is refused, and says so.
4. **The loader**, `su-agents-prs-review-done`: reads the reply (from its first `{` to
   its last `}`, in case of a code fence), resolves the OPEN comments a previous load
   made (property `FINDING`; your own comments are left alone), and adds the summary
   and each finding as an OPEN su-review comment in the worktree's `detached.org`, with
   extra properties `FINDING` and, for a range, `START_LINE`. The text is `[severity]
   title`, the body, then a line `To post:` and the suggested comment. LINE_TEXT is read
   from HEAD, or from the merge-base for a LEFT finding. A finding with a path but no
   line is on its file (`LINE` 0); one with no path, and the summary, are on
   `(general)`. These show at the top of the diff with the comments whose line is not
   in it. A missing worktree, missing or empty `result.json`, non-JSON, or a reply
   without a findings object each give a message saying which; the message also goes
   back to the window. It does not open the review itself (it runs from emacsclient,
   and would take over whatever window has focus); it says to press **`r`**, which opens
   su-review on the PR's review worktree.
5. **`P`** in the review buffer (it shadows `magit-push` there, as `A`, `R`, `S`, `O`
   shadow Magit keys; only `N` is unbound on a diff line) posts, only in a worktree with
   `agent-review/pr-url`. It takes the OPEN comments (not ADDRESSED or RESOLVED): those
   whose line is in the diff go inline (`path`, `line` where the comment is now,
   `side`, `start_line`/`start_side` for a range, moved with it), the rest go into the
   overall body (as `` `path:line` `` and the text; `(general)` ones as plain text), as
   GitHub takes review comments only on diff lines and rejects the whole review
   otherwise. Of a comment with a `To post:` line, only what follows is posted; your
   own comments are posted whole; replies never. It asks the event (COMMENT, APPROVE,
   REQUEST_CHANGES, or `pending`, which leaves a pending review to submit on GitHub),
   asks for an overall comment if there is none, shows `*review to post*` with the
   exact text, asks `yes-or-no-p`, then runs `gh api --method POST
   repos/<owner>/<repo>/pulls/<n>/reviews --input -` with `commit_id` = the worktree
   HEAD. On success every posted comment becomes ADDRESSED with a reply `** posted`
   linking the review, so it is never posted twice; on failure GitHub's and gh's error
   text is the message and nothing changes. No `[claude]` prefix: Simon posts these.
   Edit a comment before posting with `O`.
6. **`S`** in the review buffer asks questions: in a review worktree (one with
   `pr-url`) the Claude only answers. The loader keeps the headless run's
   `session_id` (a field of the `--output-format json` result) in `<git
   dir>/agent-review/session-id`, even when the review failed. The answering Claude
   runs **inside Emacs**, in claude-code-ide (ghostel terminal, side window on the
   right, width 100, with its Emacs MCP tools), beside the su-review diff, whose window
   stays. `su-agents-prs-ask`: with `default-directory` the worktree, it looks up
   claude-code-ide's session for the worktree (`claude-code-ide-mcp--sessions-for-project`
   on `claude-code-ide--get-working-directory`); if there is one, it shows it
   (`claude-code-ide--display-buffer-in-side-window`) and sends the prompt
   (`claude-code-ide-send-prompt`). Otherwise it calls `claude-code-ide` with
   `current-prefix-arg` nil (no instance name asked), `claude-code-ide-cli-extra-flags`
   let-bound to `<prompt> [--resume <session-id>] --permission-mode manual
   --strict-mcp-config --tools ... --disallowedTools ...`
   (`su-agents-prs--ask-flags`) and `claude-code-ide-mcp-allowed-tools` let-bound to
   the review's read-only tools plus claude-code-ide's Emacs tools
   (`su-agents-prs--ask-allowed`), which claude-code-ide passes as its one
   `--allowedTools`. The prompt is Claude's first input as a CLI argument, so there is
   no waiting for the terminal to be ready; it comes first in the extra flags because
   `--disallowedTools` takes every word after it, up to claude-code-ide's own
   `--mcp-config`. claude-code-ide splits its command line with
   `split-string-shell-command`, which cuts at `;`, `&` and `|` even inside quotes
   (found by the test, which builds the real command line), so the prompt has none.
   `--strict-mcp-config` is kept: it drops every configured MCP server (GitHub,
   Slack, ...) but still reads claude-code-ide's `--mcp-config`, so its Emacs tools
   (xref, imenu, tree-sitter, project info, all read-only) stay; denying GitHub's tools
   by name instead would miss any other server that can post. The IDE connection's
   `executeCode` (Lisp evaluated in this Emacs) is denied by name. These sessions live
   in the daemon: they end with it, and the agent dashboard and the session restore
   do not list them (they read tmux). The tmux path for this (`review-<n>` window,
   `--ask-command`, `--review-pane`, the busy check) was removed; `S` in a PR review
   no longer looks at tmux Claudes at all. The prompt
   (`su-agents-prs-ask-prompt`) names the comments file, the worktree and the URL and
   asks for the address-review skill's new section "A pull request under review":
   reply to the OPEN comments that ask Claude something and set them ADDRESSED (so `P`
   does not post a question meant for Claude), but leave a wording request OPEN for
   Simon to edit and post; leave comments meant for the author alone; no fix round, no
   code changes, no commits, no posting. The skill is reused rather than a separate
   prompt because its file format and reply protocol are the same; the new section
   turns the fix round off. Restricted: `--permission-mode manual` (not Simon's
   `auto`, whose classifier could approve a code edit), `--strict-mcp-config` as above,
   `--tools Read,Grep,Glob,Bash,Skill,Agent,Edit` (no Write, NotebookEdit, WebFetch),
   the review's read-only tools allowed without asking, and `--disallowedTools
   Edit(./**)` (every file of the worktree; the comments file is outside it, in the
   git dir) plus `git commit/push/checkout/switch/reset/rebase/stash` and `gh api`,
   `gh pr comment/review/merge/close/edit`, `gh issue` and `mcp__ide__executeCode`,
   denied even if approved by mistake. Not restricted: Edit cannot be allowed for the comments file alone, as
   Claude asks a person before any write in a git dir whatever the rules, so Simon
   approves each reply's edit (or allows it for the session); other Bash commands ask
   rather than being denied, as a full read-only allowlist of shell commands is not
   possible. Outside a review worktree `S` is as before (`/address-review` to the
   tmux agent working there). The review buffer redraws when the comments file changes, as
   before (a `file-notify` watch on its directory).

Why not the more obvious ways (found in the real runs on smithy-apis#787, under
`/tmp`): Claude's file tools may not write in a git dir at all, whatever the rule (and
a path rule is `Edit(//abs/path)`, `Write(...)` rules are ignored), so the shell
writes the file. `--json-schema` structured output was tried and failed twice: the
skill runs as a fork, the fork also gets the StructuredOutput tool and ends with it,
so its report is lost and the main agent reviews alone; a prompt telling the fork not
to call it was ignored. A plain JSON final reply works: the third run returned the
skill's one finding (high, `models/admin/networks.smithy` 782-794, in the diff), in
55s for $0.63, with one denial (`gh api`), and the PR's reviews and comments were
unchanged. At `low` the skill started no subagents, so the allowlist is untested
with them.

Tested in batch Emacs on a scratch tmux server (`tmux -L sutest-prs -f /dev/null`
through a wrapper on `PATH`, panes `/bin/sh`, and once `zsh -f`) against a scratch
repo with a bare origin `eero-inc/demo.git` and a `refs/pull/7/head`
(`/tmp/sut/make-repo.sh`), with fake `claude`, `gh` and `emacsclient` that log their
arguments and stdin (`gh pr view` answers the state in `/tmp/sut/gh-state/<n>`):
156 checks, all passing (`bash /tmp/sut/run.sh`), for `c`/`r`
bindings, `c`'s shell command unchanged by the shared checkout (but for `rm -f
result.json` now after `pr-url` is written), the window's fetch, worktree, `pr-url`
and `result.json`, Claude's arguments, the emacsclient call,
the loader (RIGHT, LEFT, range, file, general, outside the diff, a second load
resolving the first, your comment kept), `P` bound at a diff line, the JSON posted
(endpoint, commit, event, 4 inline comments, the body), the preview, ADDRESSED after,
a second `P` posting nothing, a refused post showing GitHub's 422 text and leaving the
comment OPEN, `pending` sending no event, each loader failure message, and `r`: with
no worktree (in the background, a second `r` refused meanwhile, then opened in this
frame at the head, detached, with `pr-url`, which `P` reads), at the head (opened at
once, no process), behind the head and clean (moved, then opened), with local changes
(opened at once, commit and changes kept, the message), no clone, no such PR and an
unreachable origin (git's text, no worktree), ready after its window is gone (only
the message), and removal: merged and closed ones removed with their refs, open ones
off the lists, listed ones (not even asked) and ones whose state check failed kept,
only `gh pr view` called, a closed one with local changes kept with git's reason said
once over two fetches, `k` (asks, no keeps it, yes removes it and its ref, local
changes kept and said each time, no worktree), submodules (the scratch repo has one,
`lib`, from a bare `sub.git`: plain `worktree remove` refuses, a clean worktree with
it initialized is removed, one with a change inside it kept and the change said), and
`S`: the session id kept, `S` bound, and with claude-code-ide's lookup, start, send
and display stubbed (batch Emacs runs no terminal) but its real command builder run
on the extra flags, its MCP server faked, and the result split as the ghostel
backend splits it: no session there (started in the worktree, no instance name, the
prompt whole as the first word after claude-code-ide's system prompt, `--resume
<id>`, manual mode, `--strict-mcp-config` with its `--mcp-config` kept, the tools,
every denial ending before `--mcp-config`, one `--allowedTools` with the review's
tools and the Emacs tools, no Write, no tmux window, the review window kept), a
session there (sent the prompt, shown in the side window beside the review window,
none started), a reply landing redrawing the review, no session id (not resumed), a
live tmux Claude in the review worktree (ignored, nothing pasted), and outside a PR
review (the old refusal, `/address-review` pasted into the tmux Claude, nothing in
Emacs). The redraw is driven by a synthetic `file-notify` event: batch Emacs in this
sandbox gets no inotify events at all (checked again with a bare probe).

### Removing review worktrees

A review worktree goes, in the background, only if `git -C <dir> status --porcelain
--ignore-submodules=none` is empty (no change, untracked files and changes inside
submodules included); then with `git -C ~/git/<repo> worktree remove --force` and its
`refs/su-reviews/<n>` with `git update-ref -d`. `--force` is needed because git
refuses any worktree with submodules without it ("working trees containing submodules
cannot be moved or removed"), clean or not, which every cloud worktree is; the status
check first keeps the no-local-changes rule. It also drops ignored files, such as
build output. Removal deletes the worktree's su-review comments too, as they live in
its git dir; for a merged or closed PR that is intended, and `k` asks first.

- **By itself** (`su-agents-prs--clean-reviews`, after every successful fetch): each
  directory `<repo>-<n>` under `~/git/reviews` whose PR the fetch did not list has its
  state asked with `gh pr view <url> --json state` (read-only), as a PR can leave the
  lists while open, once Simon has reviewed it. Only MERGED or CLOSED is removed. This
  is one small call per unlisted worktree per fetch, so it is repeated every fetch,
  not remembered: one closed later is still found. A failed call keeps the worktree.
  One that is being prepared, checked or removed is skipped.
- **Local changes**: the worktree stays, and "Kept review worktree ... of repo#n
  (closed): it has local changes:" with the status lines (or git's text if git
  failed) is said once per Emacs session; it is retried silently
  on each fetch, so it goes once the changes are committed or dropped.
- **`k`** on a row (`su-agents-prs-remove-review`): `y-or-n-p` "Remove <dir> and its
  review comments?", then the same removal; a refusal is said every time. No worktree:
  "No review worktree of repo#n".

Left out on purpose: threads waiting for your reply, team review requests, GitLab.

## Restoring the sessions after a reboot

On every re-read (`su-agents-reread-hook`), the live Claude sessions are recorded in
`~/.local/state/su-agents/sessions.json`: session id, cwd, name, tmux session, window
index and name, pane index. There is nothing to remember to save; `W` saves now anyway.

- **An ended session is never dropped from the record**, only stamped `:ended` (and
  pruned after 14 days). A reboot ends every session at once, and Emacs may watch them
  end one by one before it dies itself; dropping them would leave an empty record. A
  session Emacs never saw end, because it went down first, counts as ended when the
  record was last written.
- **The layout** is tmux-resurrect's save, run (`save.sh quiet`, in the background) when
  a session appears or moves, never within 120s of one ending, so the dying panes of a
  shutdown cannot overwrite the last good save. Resurrect restores panes at the same
  session, window and pane index the record holds.
- **`R`** lists the recorded sessions that do not run now. Those that ended within 5
  minutes of the last one, as at a reboot, are ticked, if their directory still exists;
  ones closed earlier are listed unticked. `m`/`u` tick and untick, `x` or `RET`
  restores (the keys are listed under the list): it points resurrect's `last` link at
  the newest save from before the ticked sessions ended, runs resurrect's `restore.sh`,
  then types `claude --resume <id>` into each session's pane if that pane runs only a
  shell in the session's directory, or into a new window in its tmux session (made if
  missing) otherwise.
- **The client's session is adopted**: if the frame's tmux session has a default
  numeric name (a plain `tmux` makes `0`) and the sessions' tmux session is gone, it is
  renamed to theirs before restoring. Otherwise resurrect creates the saved session
  beside it and switches the client there, onto an empty window 1, which looks like
  tmux running inside tmux.
- **`@resurrect-never-overwrite on`** (in `.tmux.conf`, and set again before each
  restore): with only one pane open, as after a reboot, resurrect would otherwise
  "restore from scratch" by replacing that pane, the Emacs frame running the restore.
- Not restored: the flags a session was started with (it resumes with the defaults),
  background subagents and shells (the resumed session sees in its history that they
  stopped), pane sizes beyond what resurrect keeps.
- Tested end to end on a scratch tmux server (`tmux -L sutest -f /dev/null`) with a fake
  `claude` that logs its pane, directory and arguments: layout saved, windows killed,
  restore resumed each session in its own pane and directory, one whose window was gone
  in a new window, the Emacs pane kept. Recording was tested against the live sessions
  with the layout save stubbed.
- **The first real reboot (2026-12-26) failed**, and the scratch test had missed why:
  it ran without Simon's tmux config, with no attached client, and in a session
  already named `eero`. After the reboot Simon started a plain `tmux` (session `0`).
  The record was right (7 sessions stamped ended at Emacs start). But `x` was not
  listed anywhere, and `RET` did nothing; then `W` saved the near-empty post-reboot
  layout as resurrect's `last`; and the restore that did run created a separate `eero`
  session and switched the client into it. Fixed with the layout chosen by time, the
  session adoption and the key help above. Retested on a scratch server
  (`tmux -L sureal`) with the real `~/.tmux.conf`, a client attached through `script`
  to session `0`, `/bin/sh` panes (zsh's startup puts the real `claude` ahead of a fake
  one in `PATH`) and a post-reboot save as `last`: one session, renamed, the client
  kept on it, the older layout restored, each session resumed in its pane.
- The second attempt restored all sessions, with two side effects, since fixed:
  resurrect renames windows that exist already to their saved names (this session's
  new window 2 became PHASE3, the name of the session saved there), so window names
  from before the restore are put back afterwards; and a session that runs elsewhere
  now left its saved place an empty shell, so after resuming, panes the restore made
  at a saved Claude place (resurrect's pane command field is `claude`, set whether
  Claude ran under a shell or as the pane) are closed if nothing was resumed there and
  their shell runs nothing. Retested on a scratch server with the real tmux config:
  a live session in the saved window 2, its own saved window 8; all 8 checks pass.
- **Tested for real on 2026-12-26** with `W`, then `tmux kill-server` (as a reboot, but
  the daemon stays), a plain `tmux` and a new frame, then `R`, `RET`, `y`: one `eero`
  session with all 8 windows in their places and names, every Claude session resumed,
  no empty windows left. Window 1 keeps the name the fresh `tmux` gave it (`zsh`), as
  windows that existed before the restore keep their names.
- Reloading `su-agents-restore.el` with `load-file` does not change
  `su-agents-restore-mode-map`, as `defvar-keymap` keeps an existing map; bind new keys
  in a running Emacs with `keymap-set`.

## Keys

Dashboard: `RET` jump to the pane (`prefix e` in tmux comes back), `v` view output, `s`
send a prompt, `A` send one prompt to every Claude session (not subagents; those
`waiting` on a prompt are asked about once, as Enter may answer it; then the whole
send is confirmed), `m` count the session at point as looked at without going to it
(`new` to `done`, `asks` to `asked`; on a subagent, its orchestrator) and move down,
`M` the same for every session, `r` review (on an orchestrator it asks "Review which
PR:"), `k` kill,
`S`/`d`/`t` show services/devices/shells, `g` refresh, `R` restore sessions after a
reboot, `W` save the session record and tmux layout now, `?` help including the states.

Review buffer: `c` comment on the line (not `C`: Magit binds that on diff lines), `A`
reply, `R` resolve, `S` submit (in a PR review: ask a Claude in Emacs, beside the diff), `P`
post to the pull request (a review opened with `r`
or made with `c` in `C-c p` only), `O` open the comments file.

Pull requests buffer: `RET` copy link, `m` hide, `d` dismiss, `D` list put away, `U`
bring all back, `r` review it yourself, `c` headless Claude review into the same review,
`k` remove its review worktree, `g` fetch. A comment is written in a compose buffer: `C-c C-c` saves, `C-c C-k`
cancels.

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
`PATH` (not `FILE`: Org reserves it), `SIDE`, `LINE`, `SHA`, `LINE_TEXT`, and on comments
from a headless PR review also `FINDING` and `START_LINE`; `LINE` 0 is a comment on a
file, or with `PATH` `(general)` on the whole change. A comment follows
its line by text, nearest to the old line number, and is shown as outdated only when the
text is gone. The same directory holds `pr-url`, `result.json` and `session-id` for a PR review.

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
4. Try `c`, `r`, `P` for real once loaded (only batch-tested so far). The PR review
   test is kept in `/tmp/sut`: `bash /tmp/sut/run.sh` runs `make-repo.sh`, starts
   `tmux -L sutest-prs -f /dev/null` with `/tmp/sut/bin` first in `PATH` and
   `default-shell /bin/sh`, then `emacs -Q --batch -L lisp -l /tmp/sut/test-prs.el`
   from `.emacs.d`, output in `/tmp/sut/test-output.txt`; `/tmp/sut/compile.sh`
   byte-compiles. Delete it when no longer needed.
