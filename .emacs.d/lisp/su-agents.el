;;; su-agents.el --- Dashboard over the agents and services in tmux -*- lexical-binding: t -*-
;;; Commentary:
;; One buffer listing every tmux pane worth knowing about: Claude
;; sessions with their state, the subagents they launched into worktrees
;; of their own, cloud-scaffold services, simulated devices.  Sessions
;; are grouped by how much they need you, each with its subagents under
;; it; services and devices by worktree.  From a row you can jump to
;; the pane in tmux, view its output, send it a prompt, kill it, or
;; review its work.
;;
;; A session's state comes from Claude's own registry,
;; ~/.claude/sessions/<pid>.json, which records each session's tmux
;; pane and whether it is busy, idle or waiting for you.  Subagents
;; have no pane; the hook claude/su-agent-status.sh records each one,
;; and the worktree it works in, in `su-agents-status-dir'.  Emacs
;; watches both directories, so nothing an agent does waits for Emacs.
;;
;; A state change only re-reads those files, which is cheap and is all
;; the mode-line counter needs.  tmux is listed again only while the
;; dashboard is on screen.
;;
;;; Code:

(require 'filenotify)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'su-tmux)

(declare-function su-review "su-review" (&optional directory recipient))

(defgroup su-agents nil
  "Dashboard over the agents and services running in tmux."
  :group 'tools)

(defcustom su-agents-status-dir
  (expand-file-name "su-agents" (or (getenv "XDG_CACHE_HOME") "~/.cache"))
  "Directory the Claude hook writes one record per subagent into."
  :type 'directory)

(defconst su-agents-sessions-dir (expand-file-name "~/.claude/sessions")
  "Claude's registry of running sessions, one <pid>.json each.")

(defcustom su-agents-refresh-interval 5
  "Seconds between tmux listings while the dashboard is visible.
State changes arrive as file events; this only picks up panes that
were opened or closed."
  :type 'number)

(defconst su-agents-buffer-name "*agents*")

(defvar su-agents--tmux nil
  "Pane plists from the last tmux listing, with :kind, :root and :target.")

(defvar su-agents--sessions (make-hash-table :test 'equal)
  "Live Claude sessions in tmux by pane id, as registry plists.")

(defvar su-agents--panes nil
  "Dashboard rows: the tmux panes with their state, then subagent rows.")

(defvar su-agents--listing nil
  "The tmux listing process while one runs.")

(defvar su-agents--watches nil
  "The `file-notify' descriptors on the registry and the status directory.")

(defvar su-agents--debounce nil
  "Timer that coalesces a burst of file events into one re-read.")

(defvar su-agents--timer nil
  "Timer that lists tmux again while the dashboard is visible.")

(defvar su-agents-hidden-kinds '(service device shell)
  "Kinds of pane the dashboard leaves out.
Group headings count the hidden services and devices.  They run by
the dozen and rarely need attention; `stack status' and `stack device
list' are the better views of those.")

;;; Model

(defun su-agents--read-json (file)
  "The plist in JSON FILE, or nil if FILE does not exist."
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (json-parse-buffer :object-type 'plist :null-object nil :array-type 'list))))

(defun su-agents--root (path)
  "The worktree containing PATH, or PATH when it is in none.
Symlinks are resolved first, so ~/.emacs.d/x finds the repository the
link points into, and ~/git/x and /local/home/.../git/x match."
  (let* ((path (file-truename path))
         (root (locate-dominating-file path ".git")))
    (directory-file-name (or root path))))

(defun su-agents--read-sessions ()
  "Claude's live interactive sessions that run in tmux, by pane id.
A pane keeps registry files of sessions that have ended, and headless
`claude -p' runs inherit the pane of the agent that started them;
neither is the pane's session."
  (let ((sessions (make-hash-table :test 'equal)))
    (dolist (file (directory-files su-agents-sessions-dir t "\\`[0-9]+\\.json\\'"))
      (let* ((session (su-agents--read-json file))
             (tmux (plist-get session :tmux)))
        (when (and tmux
                   (equal (plist-get session :kind) "interactive")
                   (process-attributes (plist-get session :pid))
                   (string-match "\\.\\(%[0-9]+\\)\\'" tmux))
          (puthash (match-string 1 tmux) session sessions))))
    sessions))

(defvar su-agents--seen (make-hash-table :test 'equal)
  "When you last looked at each pane, in epoch seconds, by pane id.")

(defconst su-agents--loaded-at (float-time)
  "When this file was loaded: what finished before then counts as seen.")

(defun su-agents--seen-at (pane-id)
  "When you last looked at PANE-ID."
  (gethash pane-id su-agents--seen su-agents--loaded-at))

(defun su-agents-mark-seen (pane-id)
  "Note that you are looking at PANE-ID now, and show it."
  (puthash pane-id (float-time) su-agents--seen)
  (su-agents--schedule-reread))

(defconst su-agents--request-regexp
  (concat "\\?[*_`)\"' ]*\\'\\|"
          (regexp-opt '("need you to" "tell me" "let me know" "want me to" "should i "
                        "shall i " "your call" "your go" "waiting for you" "up to you"
                        "do you want" "would you like")))
  "A line that asks you something: it ends in a question mark, or makes a request.")

(defun su-agents--request (text)
  "The line of TEXT asking you something, among its last five, or nil."
  (let ((case-fold-search t))
    (seq-find (lambda (line) (string-match-p su-agents--request-regexp line))
              (reverse (last (mapcar (lambda (line)
                                       (string-trim (replace-regexp-in-string "\\*\\*" "" line)))
                                     (seq-remove #'string-blank-p (split-string text "\n")))
                             5)))))

(defun su-agents--last-text (session-id)
  "The text of SESSION-ID's last assistant message, or nil.
Read from the end of its transcript, which a finished turn follows
with bookkeeping lines; tool results make lines long, so it reads
256KB."
  (when-let* ((dir (su-agents--session-dir session-id))
              (file (format "%s%s.jsonl" dir session-id))
              (size (file-attribute-size (file-attributes file))))
    (with-temp-buffer
      (insert-file-contents file nil (max 0 (- size 262144)) size)
      (goto-char (point-max))
      (let (text)
        (while (and (not text) (zerop (forward-line -1)) (not (bobp)))
          (let ((entry (ignore-error json-parse-error
                         ;; The first line read can be cut short
                         (json-parse-string (buffer-substring (point) (line-end-position))
                                            :object-type 'plist :null-object nil
                                            :false-object nil :array-type 'list))))
            (when (and (equal (plist-get entry :type) "assistant")
                       (not (plist-get entry :isSidechain)))
              (setq text (mapconcat (lambda (block) (or (plist-get block :text) ""))
                                    (plist-get (plist-get entry :message) :content)
                                    "\n")))))
        text))))

(defvar su-agents--requests (make-hash-table :test 'equal)
  "Each idle session's request line, by session id, as (TIME . LINE).
TIME is the registry's statusUpdatedAt it was read at, so a session
is read again only when it finishes another turn.")

(defun su-agents--session-request (session)
  "The line of idle registry SESSION's last message asking you something."
  (let* ((id (plist-get session :sessionId))
         (time (plist-get session :statusUpdatedAt))
         (cached (gethash id su-agents--requests)))
    (if (equal (car cached) time)
        (cdr cached)
      (cdr (puthash id (cons time (su-agents--request (or (su-agents--last-text id) "")))
                    su-agents--requests)))))

(defun su-agents--session-state (pane-id session)
  "The state of registry SESSION in PANE-ID, from Claude and from you.
Claude reports waiting (a prompt or dialog is open), busy, shell (the
turn ended but background work runs, shown as background) or idle.  An
idle session's last message asking you something makes it asks, or
asked once you have looked; otherwise it is new until you look, then
done."
  (pcase (plist-get session :status)
    ("waiting" "waiting")
    ("busy" "working")
    ;; The turn ended, but a background shell, monitor or agent still runs
    ("shell" "background")
    ("idle" (let ((seen (> (su-agents--seen-at pane-id)
                           (/ (plist-get session :statusUpdatedAt) 1000.0))))
              (if (su-agents--session-request session)
                  (if seen "asked" "asks")
                (if seen "done" "new"))))))

(defun su-agents--state (row)
  "ROW's agent state, or nil when it has none.
For a Claude session see `su-agents--session-state'; a subagent is
running, paused (on background work of its own) or done."
  (pcase (plist-get row :kind)
    ('claude (and (plist-get row :status)
                  (su-agents--session-state (plist-get row :id) (plist-get row :status))))
    ('subagent (plist-get (plist-get row :status) :state))))

(defun su-agents--note-viewed ()
  "Mark as seen the panes your tmux clients show, if any session needs it.
A turn that ends while you watch its pane is one you have seen.  Called
from the re-read itself, so it records without scheduling another."
  (let (unseen)
    (maphash (lambda (pane-id session)
               (when (member (su-agents--session-state pane-id session) '("new" "asks"))
                 (setq unseen t)))
             su-agents--sessions)
    (when unseen
      (dolist (pane-id (process-lines "tmux" "list-clients" "-F" "#{pane_id}"))
        (puthash pane-id (float-time) su-agents--seen)))))

(defun su-agents--state-time (row)
  "When ROW's agent state last changed, in epoch seconds."
  (pcase (plist-get row :kind)
    ('claude (/ (plist-get (plist-get row :status) :statusUpdatedAt) 1000.0))
    ('subagent (plist-get (plist-get row :status) :time))))

(defvar su-agents--session-dirs (make-hash-table :test 'equal)
  "Each session's project directory under ~/.claude/projects, once found.")

(defun su-agents--session-dir (session-id)
  "The project directory with SESSION-ID's transcript, <id>.jsonl, or nil."
  (or (gethash session-id su-agents--session-dirs)
      (when-let* ((file (car (file-expand-wildcards
                              (expand-file-name (format "~/.claude/projects/*/%s.jsonl"
                                                        session-id))))))
        (puthash session-id (file-name-directory file) su-agents--session-dirs))))

(defun su-agents--subagents-dir (session-id)
  "The directory with SESSION-ID's subagent transcripts and .meta.json files."
  (when-let* ((dir (su-agents--session-dir session-id))
              (subagents (format "%s%s/subagents/" dir session-id)))
    (and (file-directory-p subagents) subagents)))

(defun su-agents--subagent-meta (session-id agent)
  "The .meta.json plist Claude wrote for subagent AGENT of SESSION-ID, or nil."
  (when-let* ((dir (su-agents--subagents-dir session-id)))
    (su-agents--read-json (format "%sagent-%s.meta.json" dir agent))))

(defun su-agents--subagent-root (record orchestrator)
  "The worktree of the subagent in RECORD, if it is not ORCHESTRATOR's.
The worktree it started in comes first, which is set for an isolation
worktree; then those of the files it edited, in order, which find one
it made itself."
  (seq-find (lambda (root) (not (equal root (plist-get orchestrator :root))))
            (mapcar #'su-agents--root
                    (seq-remove #'string-empty-p
                                (cons (plist-get record :start_root)
                                      (plist-get record :roots))))))

(defvar su-agents--notified (make-hash-table :test 'equal)
  "Each session's subagent notifications, by session id, as (SIZE . TABLE).
TABLE maps each notified agent id to paused or finished.  SIZE is the
size of the transcript it was read at, so a session is read again only
when its transcript grows.")

(defconst su-agents--paused-summary "is waiting on its own background work"
  "How a task notification ends the summary of a subagent that has paused.")

(defun su-agents--notifications (session-id)
  "What SESSION-ID's task notifications last said of each subagent.
A table from agent id to paused, for one waiting on background work of
its own, or finished.  Claude notifies the session with the agent's
task id when it pauses or finishes, and again with the same id after
it resumes, so the latest notification for an id is the latest word.
Foreground subagents are not notified and are not in the table."
  (when-let* ((dir (su-agents--session-dir session-id))
              (file (format "%s%s.jsonl" dir session-id))
              (size (file-attribute-size (file-attributes file))))
    (let ((cached (gethash session-id su-agents--notified)))
      (if (equal (car cached) size)
          (cdr cached)
        (let ((latest (make-hash-table :test 'equal))
              task)
          ;; The tags in order, so each summary pairs with the task id before it
          (dolist (tag (process-lines-ignore-status
                        "grep" "-oE" "<task-id>[^<]*</task-id>|<summary>[^<]*</summary>" file))
            (if (string-match "\\`<task-id>\\(.*\\)</task-id>\\'" tag)
                (setq task (match-string 1 tag))
              (when task
                (puthash task (if (string-search su-agents--paused-summary tag) 'paused 'finished)
                         latest))))
          (cdr (puthash session-id (cons size latest) su-agents--notified)))))))

(defun su-agents--subagent-state (record)
  "The state of the subagent in hook RECORD: running, paused or done.
The hook's state stands unless the session was notified of the agent.
SubagentStop fires when a subagent pauses on background work of its
own as when it finishes, and hook events can arrive after it, so the
notifications decide: finished is done, and paused is running again
once the agent's transcript has been written since it stopped."
  (pcase (gethash (plist-get record :agent)
                  (or (su-agents--notifications (plist-get record :session))
                      (make-hash-table)))
    ('finished "done")
    ('paused (let* ((dir (su-agents--subagents-dir (plist-get record :session)))
                    (transcript (and dir (format "%sagent-%s.jsonl" dir (plist-get record :agent))))
                    (written (and transcript (file-attribute-modification-time
                                              (file-attributes transcript)))))
               ;; The hook stamps the stop a moment after the last write
               (if (and written (> (float-time written) (+ (plist-get record :time) 5)))
                   "running"
                 "paused")))
    (_ (plist-get record :state))))

(defun su-agents--subagents (claude-rows)
  "Rows for the subagents of CLAUDE-ROWS, running, paused or done.
Records of a session that is no longer the pane's are deleted.  A
subagent has no pane; its row points at its orchestrator's, the
:target that jumping and sending use.  Its :root is a worktree of
its own if it has one, else its orchestrator's.  Its state is
`su-agents--subagent-state'."
  (seq-keep
   (lambda (file)
     (string-match "\\`\\([0-9]+\\)-" (file-name-nondirectory file))
     (let* ((pane-id (concat "%" (match-string 1 (file-name-nondirectory file))))
            (session (gethash pane-id su-agents--sessions))
            (record (su-agents--read-json file)))
       (if (not (equal (plist-get record :session) (plist-get session :sessionId)))
           (progn (delete-file file) nil)
         (when-let* ((orchestrator (seq-find (lambda (row) (equal (plist-get row :id) pane-id))
                                             claude-rows))
                     (root (or (su-agents--subagent-root record orchestrator)
                               (plist-get orchestrator :root))))
           (setq record (plist-put record :state (su-agents--subagent-state record)))
           (list :kind 'subagent
                 :id (concat pane-id "/" (plist-get record :agent))
                 :target pane-id
                 :root root
                 :status record
                 :meta (su-agents--subagent-meta (plist-get record :session)
                                                 (plist-get record :agent))
                 :session (plist-get orchestrator :session)
                 :window (plist-get orchestrator :window))))))
   (directory-files su-agents-status-dir t "\\`[0-9]+-[[:alnum:]]+\\.json\\'")))

(defun su-agents--kind (pane)
  "What PANE runs: claude, device, service or shell."
  (cond ((equal (plist-get pane :command) "claude") 'claude)
        ((not (string-empty-p (plist-get pane :device))) 'device)
        ((plist-get pane :service) 'service)
        (t 'shell)))

(defvar su-agents-reread-hook nil
  "Functions run after each re-read of agent state, with no arguments.
`su-agents--sessions' and `su-agents--tmux' are current when they run,
the second as of the last tmux listing.")

(defun su-agents--reread ()
  "Re-read agent state from the files, then redraw what shows it.
Cheap: the registry and the subagent records, no tmux."
  (make-directory su-agents-status-dir t)
  (setq su-agents--sessions (su-agents--read-sessions))
  (su-agents--note-viewed)
  (let ((rows (mapcar (lambda (pane)
                        (if (eq (plist-get pane :kind) 'claude)
                            (append (list :status (gethash (plist-get pane :id) su-agents--sessions))
                                    pane)
                          pane))
                      su-agents--tmux)))
    (setq su-agents--panes
          (append rows (su-agents--subagents
                        (seq-filter (lambda (row) (eq (plist-get row :kind) 'claude)) rows)))))
  (run-hooks 'su-agents-reread-hook)
  (force-mode-line-update t)
  (when-let* ((buffer (get-buffer su-agents-buffer-name)))
    (with-current-buffer buffer
      (su-agents--render))))

(defun su-agents--update (panes)
  "Store PANES from tmux, then re-read agent state."
  (setq su-agents--tmux
        (mapcar (lambda (pane)
                  (append (list :kind (su-agents--kind pane)
                                :target (plist-get pane :id)
                                :root (su-agents--root (plist-get pane :path)))
                          pane))
                panes))
  (su-agents--reread))

(defun su-agents-refresh ()
  "List tmux again, asynchronously, unless a listing is still running."
  (interactive)
  (unless (process-live-p su-agents--listing)
    (setq su-agents--listing (su-tmux-list-panes #'su-agents--update))))

(defun su-agents-agents-in (root)
  "The Claude sessions and subagents whose worktree is ROOT.
Send to a row's :target: for a subagent that is its orchestrator."
  (seq-filter (lambda (row)
                (and (memq (plist-get row :kind) '(claude subagent))
                     (equal (plist-get row :root) (su-agents--root root))))
              su-agents--panes))

(defun su-agents--row (id)
  "The dashboard row with ID, or nil."
  (seq-find (lambda (row) (equal (plist-get row :id) id)) su-agents--panes))

(defun su-agents-live-p (row)
  "Non-nil if the pane ROW sends to still runs Claude."
  (eq (plist-get (su-agents--row (plist-get row :target)) :kind) 'claude))

(defun su-agents-describe (row)
  "ROW as one short line: where it runs and what it does."
  (format "%s:%s %s" (plist-get row :session) (plist-get row :window)
          (truncate-string-to-width (su-agents--what row) 60 nil nil "…")))

(defun su-agents-send-to (pane-id text)
  "Type TEXT into the Claude in PANE-ID and press Enter.
If that Claude is waiting on a prompt, the Enter would answer it, so
ask first."
  (let ((row (su-agents--row pane-id)))
    (when (and (equal (su-agents--state row) "waiting")
               (not (y-or-n-p (format "%s is waiting on a prompt, and Enter may answer it.  Send anyway? "
                                      (su-agents-describe row)))))
      (user-error "Not sent"))
    (su-tmux-send pane-id text)
    (su-agents-mark-seen pane-id)))

;;; Dashboard

(defun su-agents--active-subagents (session)
  "The rows of SESSION's subagents that are running or paused."
  (seq-filter (lambda (row) (and (eq (plist-get row :kind) 'subagent)
                                 (equal (plist-get row :target) (plist-get session :id))
                                 (member (su-agents--state row) '("running" "paused"))))
              su-agents--panes))

(defun su-agents--shown-state (row)
  "ROW's state as the dashboard shows it.
A session whose turn has ended, or that waits on background work, is
working while a subagent of its own runs or is paused.  One that is
waiting on a prompt or asked you something is not: it still needs you."
  (let ((state (su-agents--state row)))
    (if (and (eq (plist-get row :kind) 'claude)
             (member state '("done" "new" "background" nil))
             (su-agents--active-subagents row))
        "working"
      state)))

(defun su-agents--status-cell (row)
  "The Status column for ROW."
  (pcase (plist-get row :kind)
    ((or 'claude 'subagent)
     (if-let* ((state (su-agents--shown-state row)))
         (propertize state
                     'face (pcase state
                             ((or "waiting" "asks") 'error)
                             ((or "working" "background") 'warning)
                             ("new" 'success)
                             (_ 'shadow)))
       "-"))
    ((or 'service 'device) "running")
    (_ "")))

(defun su-agents--what (row)
  "The Name column for ROW: the task, service or device it runs."
  (pcase (plist-get row :kind)
    ;; Claude prefixes its title with a spinner or a ✳
    ('claude (replace-regexp-in-string "\\`[^[:alnum:]]+ " "" (plist-get row :title)))
    ('subagent (let ((meta (plist-get row :meta)))
                 (string-join (delq nil (list (plist-get (plist-get row :status) :type)
                                              (plist-get meta :description)))
                              ": ")))
    ('device (plist-get row :device))
    ('service (plist-get row :service))
    (_ (plist-get row :title))))

(defun su-agents--ask (row)
  "The Ask column for ROW: what a session in asks or asked asks you."
  (if (member (su-agents--state row) '("asks" "asked"))
      (su-agents--session-request (plist-get row :status))
    ""))

(defvar su-agents--repos (make-hash-table :test 'equal)
  "The repository name of each worktree root, once worked out.")

(defun su-agents--repo (root)
  "The name of the repository worktree ROOT belongs to.
That is the last part of its origin URL, so the clones cloud-3 and
cloud-4 and every worktree of them are all cloud.  Read from the git
config, which a linked worktree shares with its repository: its .git
is a file pointing at <repo>/.git/worktrees/<name>.  Without an
origin, or outside any repository, the directory's name."
  (with-memoization (gethash root su-agents--repos)
    (let* ((dot-git (expand-file-name ".git" root))
           (common (if (file-regular-p dot-git)
                       (with-temp-buffer
                         (insert-file-contents dot-git)
                         (string-match "\\`gitdir: \\(.*\\)" (buffer-string))
                         ;; <common>/worktrees/<name>
                         (file-name-directory
                          (directory-file-name
                           (file-name-directory
                            (expand-file-name (match-string 1 (buffer-string)) root)))))
                     dot-git))
           (config (expand-file-name "config" common))
           (url (when (file-exists-p config)
                  (with-temp-buffer
                    (insert-file-contents config)
                    (and (re-search-forward "^\\[remote \"origin\"\\]" nil t)
                         (re-search-forward "^[ \t]*url[ \t]*=[ \t]*\\(.+?\\)[ \t]*$"
                                            (save-excursion (or (re-search-forward "^\\[" nil t)
                                                                (point-max)))
                                            t)
                         (match-string 1))))))
      (if url
          (string-remove-suffix ".git" (file-name-nondirectory (directory-file-name url)))
        (file-name-nondirectory root)))))

(defcustom su-agents-stale-after 86400
  "Seconds after which a finished session or subagent is shown dimmed."
  :type 'number)

(defun su-agents--stale-p (row)
  "Non-nil if ROW finished more than `su-agents-stale-after' seconds ago."
  (and (member (su-agents--state row) '("done" "asked"))
       (> (- (float-time) (su-agents--state-time row)) su-agents-stale-after)))

(defconst su-agents--attention
  '(("Needs you" "waiting" "asks" "new" "asked")
    ("Working" "working" "background")
    ("Idle" "asked" "done" nil))
  "The session groups, in order, with the states that put a session in each.
Sessions needing you are in the order of these states, newest first
within a state; idle ones are newest first.  A session in asked needs
you until it is stale, then it is idle; see `su-agents--group-of'.  A
Claude pane without a registry entry has no state and counts as idle.")

(defun su-agents--group-of (row)
  "The heading in `su-agents--attention' of the group session ROW belongs in."
  (let ((state (su-agents--shown-state row)))
    (if (and (equal state "asked") (su-agents--stale-p row))
        "Idle"
      (car (seq-find (lambda (group) (member state (cdr group))) su-agents--attention)))))

(defconst su-agents--column-caps '((0 . 16) (1 . 40) (2 . 24))
  "Columns fitted to their longest cell, as (INDEX . MOST-WIDTH).")

(defun su-agents--entry (row)
  "ROW as a `tabulated-list' entry.  A subagent is indented under its orchestrator."
  ;; `tabulated-list-print' truncates a cell only at the window edge
  (let ((name (truncate-string-to-width
               (if (eq (plist-get row :kind) 'subagent)
                   (concat "└ " (su-agents--what row))
                 (su-agents--what row))
               (alist-get 1 su-agents--column-caps) nil nil "…"))
        (repo (truncate-string-to-width (su-agents--repo (plist-get row :root))
                                        (alist-get 2 su-agents--column-caps) nil nil "…")))
    (list (plist-get row :id)
          (vector (su-agents--status-cell row)
                  (if (su-agents--stale-p row) (propertize name 'face 'shadow) name)
                  (if (su-agents--stale-p row) (propertize repo 'face 'shadow) repo)
                  (su-agents--ask row)))))

(defun su-agents--newest-first (rows)
  "ROWS sorted by when their state last changed, newest first."
  (sort rows (lambda (a b)
               (> (if (su-agents--state a) (su-agents--state-time a) 0)
                  (if (su-agents--state b) (su-agents--state-time b) 0)))))

(defun su-agents--session-groups ()
  "The Claude sessions grouped by how much they need you, newest first.
Each session's running and paused subagents follow it, newest first;
a finished subagent is history, and its session's state tells what
came of it."
  (let ((sessions (seq-filter (lambda (row) (eq (plist-get row :kind) 'claude)) su-agents--panes)))
    (seq-keep (pcase-lambda (`(,heading . ,states))
                (when-let* ((members (seq-filter (lambda (row) (equal (su-agents--group-of row) heading))
                                                 sessions)))
                  (cons (propertize heading 'face 'bold)
                        (mapcan (lambda (session)
                                  (mapcar #'su-agents--entry
                                          (cons session
                                                (su-agents--newest-first
                                                 (su-agents--active-subagents session)))))
                                (if (equal heading "Idle")
                                    (su-agents--newest-first members)
                                  ;; `sort' is stable: newest first within each state
                                  (sort (su-agents--newest-first members)
                                        (lambda (a b)
                                          (< (seq-position states (su-agents--shown-state a))
                                             (seq-position states (su-agents--shown-state b))))))))))
              su-agents--attention)))

(defun su-agents--hidden-p (pane)
  "Non-nil if PANE's kind is one the dashboard leaves out."
  (memq (plist-get pane :kind) su-agents-hidden-kinds))

(defun su-agents--has-kind-p (kinds panes)
  "Non-nil if any of PANES is of one of KINDS."
  (seq-some (lambda (pane) (memq (plist-get pane :kind) kinds)) panes))

(defun su-agents--worktree-name (root)
  "Short name of worktree ROOT.
Claude's isolation worktrees are <repo>/.claude/worktrees/agent-<id>;
those are named after their repo and a short id."
  (if (string-match "/\\([^/]+\\)/\\.claude/worktrees/agent-\\([[:alnum:]]\\{8\\}\\)" root)
      (format "%s ▸ agent-%s" (match-string 1 root) (match-string 2 root))
    (file-name-nondirectory root)))

(defun su-agents--heading (root panes)
  "The heading of ROOT's stack group.
It counts the hidden services and devices in PANES."
  (let ((counts (seq-keep (lambda (kind)
                            (let ((n (seq-count (lambda (pane)
                                                  (and (eq (plist-get pane :kind) kind)
                                                       (su-agents--hidden-p pane)))
                                                panes)))
                              (and (> n 0) (format "%d %s%s" n kind (if (= n 1) "" "s")))))
                          ;; Nearly every worktree has a spare shell or two
                          '(service device))))
    (concat (propertize (su-agents--worktree-name root) 'face 'bold)
            (when counts
              (propertize (format "  (%s hidden)" (string-join counts ", ")) 'face 'shadow)))))

(defun su-agents--stack-groups ()
  "The services, devices and shells as one group per worktree, by name.
A worktree is left out when none of them would show and it runs no
stack, so stray shells do not add empty groups."
  (let ((groups (seq-filter
                 (pcase-lambda (`(,_root . ,panes))
                   (or (seq-remove #'su-agents--hidden-p panes)
                       (su-agents--has-kind-p '(service device) panes)))
                 (seq-group-by (lambda (pane) (plist-get pane :root))
                               (seq-remove (lambda (pane) (memq (plist-get pane :kind) '(claude subagent)))
                                           su-agents--panes)))))
    (mapcar (pcase-lambda (`(,root . ,panes))
              (cons (su-agents--heading root panes)
                    (mapcar #'su-agents--entry
                            (sort (seq-remove #'su-agents--hidden-p panes)
                                  (lambda (a b)
                                    (< (seq-position '(service device shell) (plist-get a :kind))
                                       (seq-position '(service device shell) (plist-get b :kind))))))))
            (sort groups (pcase-lambda (`(,a . ,_) `(,b . ,_))
                           (string< (su-agents--worktree-name a) (su-agents--worktree-name b)))))))

(defvar su-agents-group-functions nil
  "Functions returning more dashboard groups, shown before the sessions.
Each returns a list of (HEADING . ENTRIES), as `tabulated-list-groups'.")

(defvar su-agents-row-functions nil
  "Functions handling an action on a dashboard row that is not a pane.
Each is called with ACTION, `jump' or `mark-seen', and the row's id,
and returns non-nil if it handled them.")

(defun su-agents--groups ()
  "The dashboard groups: any from `su-agents-group-functions', the
Claude sessions, then the stacks by worktree."
  (append (mapcan #'funcall su-agents-group-functions)
          (su-agents--session-groups)
          (su-agents--stack-groups)))

(defun su-agents--line-of (id)
  "Position of the dashboard row for pane ID, or nil."
  (save-excursion
    (goto-char (point-min))
    (let (found)
      (while (and (not found) (not (eobp)))
        (if (equal (tabulated-list-get-id) id)
            (setq found (point))
          (forward-line 1)))
      found)))

(defun su-agents--render ()
  "Redraw the dashboard from `su-agents--panes' if anything in it changed.
Each window showing it stays on its row: `tabulated-list-print' only
restores the buffer's point, and a window that is not selected, such
as the dashboard while the minibuffer reads a prompt, has its own.  A
window on a group heading, which is no row, stays on its line."
  (let ((groups (su-agents--groups)))
    ;; Faces count too: a row turns dim with no change to its text
    (unless (equal-including-properties groups tabulated-list-groups)
      (let ((places (mapcar (lambda (window)
                              (save-excursion
                                (goto-char (window-point window))
                                (list window (tabulated-list-get-id) (line-number-at-pos))))
                            (get-buffer-window-list nil nil t))))
        (setq tabulated-list-groups groups)
        (su-agents--fit-columns groups)
        (tabulated-list-print t)
        (pcase-dolist (`(,window ,id ,line) places)
          (set-window-point window (or (and id (su-agents--line-of id))
                                       (save-excursion
                                         (goto-char (point-min))
                                         (forward-line (1- line))
                                         (point)))))))))

(defun su-agents--fit-columns (groups)
  "Fit each column in `su-agents--column-caps' to its longest cell in GROUPS."
  (let ((changed nil))
    (pcase-dolist (`(,column . ,cap) su-agents--column-caps)
      (let ((width (min cap
                        (apply #'max (string-width (car (aref tabulated-list-format column)))
                               (mapcan (pcase-lambda (`(,_ . ,entries))
                                         (mapcar (lambda (entry) (string-width (aref (cadr entry) column)))
                                                 entries))
                                       groups)))))
        (unless (= width (cadr (aref tabulated-list-format column)))
          (unless changed
            ;; A copy: the format is a quoted constant in the mode body
            (setq tabulated-list-format (copy-tree tabulated-list-format t)
                  changed t))
          (setf (cadr (aref tabulated-list-format column)) width))))
    (when changed
      (tabulated-list-init-header))))

(defun su-agents--pane-at-point ()
  "The row at point."
  (let ((id (or (tabulated-list-get-id) (user-error "No pane on this line"))))
    (or (su-agents--row id)
        (if (run-hook-with-args-until-success 'su-agents-row-functions 'describe id)
            (user-error "Not an agent: RET opens it, m hides it")
          (user-error "Pane %s is gone; g to refresh" id)))))

(defun su-agents-jump ()
  "Switch tmux to the pane at point.  `prefix e' in tmux comes back."
  (interactive)
  (unless (run-hook-with-args-until-success 'su-agents-row-functions 'jump (tabulated-list-get-id))
    (let ((target (plist-get (su-agents--pane-at-point) :target)))
      (su-tmux-jump target)
      (su-agents-mark-seen target))))

(defun su-agents-view ()
  "Show the output of the pane at point in an Emacs buffer."
  (interactive)
  (let ((pane (su-agents--pane-at-point)))
    (su-agents-mark-seen (plist-get pane :target))
    (su-tmux-view (plist-get pane :target)
                  (format "%s:%s %s" (plist-get pane :session) (plist-get pane :window)
                          (su-agents--what pane)))))

(defun su-agents-send (pane-id text)
  "Type TEXT into PANE-ID, the pane at point, and press Enter.
The pane is read before the prompt: the dashboard can redraw while
you type, and the row at point afterwards may be another one."
  (interactive
   (let ((pane (su-agents--pane-at-point)))
     (list (plist-get pane :target)
           (read-string
            (if (eq (plist-get pane :kind) 'subagent)
                (format "Send to its orchestrator %s:%s: "
                        (plist-get pane :session) (plist-get pane :window))
              (format "Send to %s: " (su-agents--what pane)))))))
  (su-agents-send-to pane-id text))

(defun su-agents-mark-at-point-seen ()
  "Count the session at point as looked at, without going to it.
new becomes done and asks asked, as when you jump to it or view it.
For a subagent, its orchestrator.  Then the next line."
  (interactive)
  (unless (run-hook-with-args-until-success 'su-agents-row-functions 'mark-seen (tabulated-list-get-id))
    (su-agents-mark-seen (plist-get (su-agents--pane-at-point) :target)))
  (forward-line 1))

(defun su-agents-mark-all-seen ()
  "Count every Claude session as looked at."
  (interactive)
  (maphash (lambda (pane-id _) (puthash pane-id (float-time) su-agents--seen))
           su-agents--sessions)
  (su-agents--schedule-reread)
  (message "Marked every session seen"))

(defun su-agents-send-all (text)
  "Type TEXT into every Claude session and press Enter.
Subagents have no pane of their own and are left out.  For a session
waiting on a prompt the Enter may answer it, so those are asked about
once, together; then the whole send is confirmed."
  (interactive (list (read-string "Send to every Claude session: ")))
  (let* ((sessions (seq-filter (lambda (row) (and (eq (plist-get row :kind) 'claude)
                                                  (plist-get row :status)))
                               su-agents--panes))
         (waiting (seq-filter (lambda (row) (equal (su-agents--state row) "waiting")) sessions))
         (targets (if (and waiting
                           (not (y-or-n-p
                                 (format "%d waiting on a prompt (%s), and Enter may answer it.  Send to %s too? "
                                         (length waiting)
                                         (mapconcat #'su-agents--what waiting ", ")
                                         (if (cdr waiting) "them" "it")))))
                      (seq-difference sessions waiting)
                    sessions)))
    (unless targets
      (user-error "No Claude session to send to"))
    (unless (y-or-n-p (format "Send to %d session%s? " (length targets) (if (cdr targets) "s" "")))
      (user-error "Not sent"))
    (dolist (row targets)
      (su-tmux-send (plist-get row :id) text)
      (su-agents-mark-seen (plist-get row :id)))
    (message "Sent to %d session%s%s" (length targets) (if (cdr targets) "s" "")
             (if (= (length targets) (length sessions))
                 ""
               (format ", not to the %d waiting" (length waiting))))))

(defun su-agents-kill ()
  "Kill the pane at point, after asking."
  (interactive)
  (let ((pane (su-agents--pane-at-point)))
    (when (eq (plist-get pane :kind) 'subagent)
      (user-error "A subagent has no pane of its own; its orchestrator is %s:%s"
                  (plist-get pane :session) (plist-get pane :window)))
    (when (yes-or-no-p (format "Kill pane %s:%s (%s)? "
                               (plist-get pane :session) (plist-get pane :window)
                               (su-agents--what pane)))
      (su-tmux-kill-pane (plist-get pane :id))
      (su-agents-refresh))))

;;; PRs

(defun su-agents--branch (root)
  "The branch checked out in worktree ROOT, or nil on a detached HEAD."
  (car (process-lines "git" "-C" root "branch" "--show-current")))

(defconst su-agents--edits-command
  "grep -H -E '\"name\":\"(Edit|Write|NotebookEdit)\"' agent-*.jsonl | jq -R -r '
     capture(\"^agent-(?<agent>[^.]+)\\\\.jsonl:(?<line>.*)$\") as $m
     | $m.line | fromjson? | .message.content[]?
     | select(.type == \"tool_use\" and (.name | test(\"^(Edit|Write|NotebookEdit)$\")))
     | [$m.agent, (.input.file_path // .input.notebook_path)] | @tsv'"
  "Shell pipeline printing each subagent file edit as agent<TAB>path.
grep keeps only the transcript lines with an edit, which is a small
part of them, so jq does not parse megabytes of transcript.  A line is
parsed with fromjson?, so the half-written last line of a running
subagent's transcript is skipped instead of failing.")

(defun su-agents--session-prs (session-id)
  "The worktrees the subagents of SESSION-ID edited files in, newest first.
Each is (ROOT . META), META being the .meta.json plist of the latest
subagent that edited there.  Read from the transcripts, so it covers
subagents that ran before the status hook was installed."
  (when-let* ((dir (su-agents--subagents-dir session-id)))
    (let* ((default-directory dir)
           ;; Newest transcript first, so the first agent seen in a worktree is its latest
           (order (mapcar (lambda (file) (string-remove-prefix "agent-" (file-name-base file)))
                          (sort (directory-files dir nil "\\`agent-.*\\.jsonl\\'")
                                #'file-newer-than-file-p)))
           (edits (seq-group-by #'car (mapcar (lambda (line) (split-string line "\t"))
                                              (process-lines "sh" "-c" su-agents--edits-command))))
           (latest (make-hash-table :test 'equal))
           roots)
      (dolist (agent order)
        (pcase-dolist (`(,_ ,path) (cdr (assoc agent edits)))
          (let ((directory (file-name-directory path)))
            ;; Worktrees removed since, and edits outside any repository, are not PRs
            (when (and (file-directory-p directory)
                       (locate-dominating-file (file-truename directory) ".git"))
              (let ((root (su-agents--root directory)))
                (unless (gethash root latest)
                  (puthash root agent latest)
                  (push root roots)))))))
      (mapcar (lambda (root)
                (cons root (su-agents--subagent-meta session-id (gethash root latest))))
              (nreverse roots)))))

(defun su-agents--pr (root what)
  "A `su-agents--prs' choice for worktree ROOT, described by WHAT."
  (cons (format "%-40s %-30s %s"
                (or (su-agents--branch root) "(detached)")
                (su-agents--worktree-name root)
                (truncate-string-to-width what 60 nil nil "…"))
        root))

(defun su-agents--prs (row)
  "The worktrees ROW's work is in, as (LABEL . ROOT), one per would-be PR.
For a Claude session: those its subagents edited files in, newest
first, then its own.  For a subagent: its worktree."
  (if (eq (plist-get row :kind) 'subagent)
      (list (su-agents--pr (plist-get row :root) (su-agents--what row)))
    (let ((own (plist-get row :root))
          (session (plist-get (plist-get row :status) :sessionId)))
      (append
       (seq-keep (pcase-lambda (`(,root . ,meta))
                   (unless (equal root own)
                     (su-agents--pr root (format "%s: %s" (plist-get meta :agentType)
                                                 (plist-get meta :description)))))
                 (and session (su-agents--session-prs session)))
       (list (su-agents--pr own "the session's own worktree"))))))

(defun su-agents-review ()
  "Review a PR of the row at point: a worktree its work is in.
An orchestrator's subagents work in worktrees of their own, so for a
Claude session with any, this asks which one."
  (interactive)
  (let* ((row (su-agents--pane-at-point))
         (prs (su-agents--prs row)))
    (su-review (if (cdr prs)
                   (cdr (assoc (completing-read "Review which PR: " prs nil t) prs))
                 (cdar prs))
               row)))

;;; Showing and hiding

(defun su-agents--toggle-kind (kind)
  "Show KIND of pane if it is hidden, hide it if it is shown."
  (setq su-agents-hidden-kinds
        (if (memq kind su-agents-hidden-kinds)
            (remq kind su-agents-hidden-kinds)
          (cons kind su-agents-hidden-kinds)))
  (su-agents--render))

(defun su-agents-toggle-shells ()
  "Show or hide plain shell panes."
  (interactive)
  (su-agents--toggle-kind 'shell))

(defun su-agents-toggle-devices ()
  "Show or hide simulated device panes."
  (interactive)
  (su-agents--toggle-kind 'device))

(defun su-agents-toggle-services ()
  "Show or hide cloud-scaffold service panes."
  (interactive)
  (su-agents--toggle-kind 'service))

(defvar-keymap su-agents-mode-map
  :parent tabulated-list-mode-map
  "RET" #'su-agents-jump
  "v"   #'su-agents-view
  "s"   #'su-agents-send
  "A"   #'su-agents-send-all
  "m"   #'su-agents-mark-at-point-seen
  "M"   #'su-agents-mark-all-seen
  "k"   #'su-agents-kill
  "r"   #'su-agents-review
  "S"   #'su-agents-toggle-services
  "d"   #'su-agents-toggle-devices
  "t"   #'su-agents-toggle-shells
  "g"   #'su-agents-refresh)

(define-derived-mode su-agents-mode tabulated-list-mode "Agents"
  "Dashboard over the Claude sessions, services and devices in tmux.
Claude sessions come first, grouped into Needs you (waiting, asks, new,
asked under a day), Working and Idle, newest first, each with its
running and paused subagents indented under it.  Sessions finished
more than a day ago are dimmed.
Then one group per worktree for the services, devices and shells,
which are hidden until toggled; their headings count the hidden
services and devices.

A Claude session's Status is one of:
  waiting     a prompt or dialog is open, and the Enter of a send answers it
  working     Claude is busy, or a subagent of its own runs or is paused
  background  its turn ended, but a background shell, monitor or agent runs
  asks        its turn ended asking you something, shown in Ask
  new         its turn ended, and you have not looked since
  asked       asks, but you have looked since
  done        its turn ended, and you have looked since
A subagent is running, or paused on background work of its own.
Jumping to a pane, viewing it, sending to it, or having it on screen
in tmux when the turn ends counts as looking.  The mode line counts
waiting and asks as ⚑, new as ✓.
\\{su-agents-mode-map}"
  (setq tabulated-list-format [("Status" 12 nil)
                               ("Name" 4 nil)
                               ("Repo" 4 nil)
                               ("Ask" 0 nil)])
  (setq tabulated-list-padding 1)
  (tabulated-list-init-header))

;;;###autoload
(defun su-agents ()
  "Show the agent dashboard."
  (interactive)
  (let ((buffer (get-buffer-create su-agents-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'su-agents-mode)
        (su-agents-mode))
      (su-agents--render))
    (pop-to-buffer-same-window buffer)
    (su-agents-refresh)))

;;; Watching for state changes

(defun su-agents--schedule-reread (&rest _)
  "Re-read state shortly, folding a burst of file events into one re-read."
  (unless (timerp su-agents--debounce)
    (setq su-agents--debounce
          (run-with-timer 0.3 nil (lambda ()
                                    (setq su-agents--debounce nil)
                                    (su-agents--reread))))))

(defun su-agents--tick ()
  "List tmux again if the dashboard is on screen."
  (when-let* ((buffer (get-buffer su-agents-buffer-name)))
    (when (get-buffer-window buffer t)
      (su-agents-refresh))))

(defun su-agents--mode-line ()
  "Mode line text counting the agents that need you, or nil for none.
⚑ counts those waiting on a prompt or asking you something, ✓ those
with a result you have not looked at."
  (let ((need 0) (new 0))
    (maphash (lambda (pane-id session)
               (pcase (su-agents--session-state pane-id session)
                 ((or "waiting" "asks") (setq need (1+ need)))
                 ("new" (setq new (1+ new)))))
             su-agents--sessions)
    (when (> (+ need new) 0)
      (propertize (concat " "
                          (and (> need 0) (propertize (format "⚑%d" need) 'face 'error))
                          (and (> need 0) (> new 0) " ")
                          (and (> new 0) (propertize (format "✓%d" new) 'face 'success))
                          " ")
                  'help-echo "Agents that need you; mouse-1 opens the dashboard"
                  'mouse-face 'mode-line-highlight
                  'local-map (make-mode-line-mouse-map 'mouse-1 #'su-agents)))))

(defconst su-agents--mode-line-entry '(:eval (su-agents--mode-line)))

;;;###autoload
(define-minor-mode su-agents-watch-mode
  "Track agent state from Claude's registry and the subagent hook.
Also counts the agents waiting for you in the mode line."
  :global t
  (mapc #'file-notify-rm-watch su-agents--watches)
  (setq su-agents--watches nil)
  (when (timerp su-agents--timer)
    (cancel-timer su-agents--timer))
  (setq global-mode-string (delete su-agents--mode-line-entry global-mode-string))
  (when su-agents-watch-mode
    (make-directory su-agents-status-dir t)
    (setq su-agents--watches
          (mapcar (lambda (dir)
                    (file-notify-add-watch dir '(change) #'su-agents--schedule-reread))
                  (list su-agents-sessions-dir su-agents-status-dir)))
    (setq su-agents--timer
          (run-with-timer su-agents-refresh-interval su-agents-refresh-interval
                          #'su-agents--tick))
    (push su-agents--mode-line-entry global-mode-string)
    (su-agents-refresh)))

(provide 'su-agents)
;;; su-agents.el ends here
