;;; su-agents.el --- Dashboard over the agents and services in tmux -*- lexical-binding: t -*-
;;; Commentary:
;; One buffer listing every tmux pane worth knowing about: Claude
;; sessions with their state, the subagents they launched into worktrees
;; of their own, cloud-scaffold services, simulated devices.  Rows are
;; grouped by worktree.  From a row you can jump to the pane in tmux,
;; view its output, send it a prompt, kill it, or review its work.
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

(defun su-agents--state (row)
  "ROW's agent state: waiting, working or done; nil when it has none."
  (pcase (plist-get row :kind)
    ('claude (pcase (plist-get (plist-get row :status) :status)
               ("waiting" "waiting")
               ("busy" "working")
               ("idle" "done")))
    ('subagent (plist-get (plist-get row :status) :state))))

(defun su-agents--state-time (row)
  "When ROW's agent state last changed, in epoch seconds."
  (pcase (plist-get row :kind)
    ('claude (/ (plist-get (plist-get row :status) :statusUpdatedAt) 1000.0))
    ('subagent (plist-get (plist-get row :status) :time))))

(defvar su-agents--subagents-dirs (make-hash-table :test 'equal)
  "Each session's transcript directory for subagents, once found.")

(defun su-agents--subagents-dir (session-id)
  "The directory with SESSION-ID's subagent transcripts and .meta.json files."
  (or (gethash session-id su-agents--subagents-dirs)
      (when-let* ((dir (car (file-expand-wildcards
                             (expand-file-name (format "~/.claude/projects/*/%s/subagents"
                                                       session-id))))))
        (puthash session-id (file-name-as-directory dir) su-agents--subagents-dirs))))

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

(defun su-agents--subagents (claude-rows)
  "Rows for subagents of CLAUDE-ROWS with a worktree of their own.
Records of a session that is no longer the pane's are deleted.  A
subagent has no pane; its row points at its orchestrator's, the
:target that jumping and sending use.  Subagents working in their
orchestrator's worktree, like reviewers and verifiers, are left out."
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
                     (root (su-agents--subagent-root record orchestrator)))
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

(defun su-agents--reread ()
  "Re-read agent state from the files, then redraw what shows it.
Cheap: the registry and the subagent records, no tmux."
  (make-directory su-agents-status-dir t)
  (setq su-agents--sessions (su-agents--read-sessions))
  (let ((rows (mapcar (lambda (pane)
                        (if (eq (plist-get pane :kind) 'claude)
                            (append (list :status (gethash (plist-get pane :id) su-agents--sessions))
                                    pane)
                          pane))
                      su-agents--tmux)))
    (setq su-agents--panes
          (append rows (su-agents--subagents
                        (seq-filter (lambda (row) (eq (plist-get row :kind) 'claude)) rows)))))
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
    (su-tmux-send pane-id text)))

;;; Dashboard

(defun su-agents--age (time)
  "How long ago TIME (epoch seconds) was, as 12s, 3m, 2h or 4d."
  (let ((seconds (- (float-time) time)))
    (cond ((< seconds 60) (format "%ds" seconds))
          ((< seconds 3600) (format "%dm" (/ seconds 60)))
          ((< seconds 86400) (format "%dh" (/ seconds 3600)))
          (t (format "%dd" (/ seconds 86400))))))

(defun su-agents--status-cell (row)
  "The Status column for ROW."
  (pcase (plist-get row :kind)
    ((or 'claude 'subagent)
     (if-let* ((state (su-agents--state row)))
         (propertize (format "%s %s" state (su-agents--age (su-agents--state-time row)))
                     'face (pcase state
                             ("waiting" 'error)
                             ("working" 'warning)
                             (_ 'success)))
       "-"))
    ((or 'service 'device) "running")
    (_ "")))

(defun su-agents--what (row)
  "The What column for ROW: the task, service or device it runs."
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

(defconst su-agents--kinds '(claude subagent service device shell)
  "Every kind of row, in the order a group lists them.")

(defun su-agents--sort-key (pane)
  "Claude sessions and subagents first, then services, devices and shells.
Within a kind, by session and window."
  (list (seq-position su-agents--kinds (plist-get pane :kind))
        (plist-get pane :session)
        (string-to-number (plist-get pane :window))))

(defun su-agents--key< (a b)
  "Compare sort keys A and B element by element."
  (let (result decided)
    (while (and a (not decided))
      (let ((x (pop a)) (y (pop b)))
        (unless (equal x y)
          (setq decided t
                result (if (stringp x) (string< x y) (< x y))))))
    result))

(defun su-agents--hidden-p (pane)
  "Non-nil if PANE's kind is one the dashboard leaves out."
  (memq (plist-get pane :kind) su-agents-hidden-kinds))

(defun su-agents--has-kind-p (kinds panes)
  "Non-nil if any of PANES is of one of KINDS."
  (seq-some (lambda (pane) (memq (plist-get pane :kind) kinds)) panes))

(defun su-agents--worktree-name (root)
  "Short name of worktree ROOT for a group heading.
Claude's isolation worktrees are <repo>/.claude/worktrees/agent-<id>;
those are named after their repo and a short id."
  (if (string-match "/\\([^/]+\\)/\\.claude/worktrees/agent-\\([[:alnum:]]\\{8\\}\\)" root)
      (format "%s ▸ agent-%s" (match-string 1 root) (match-string 2 root))
    (file-name-nondirectory root)))

(defun su-agents--heading (root panes)
  "The heading of ROOT's group, counting the hidden services and devices in PANES."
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

(defun su-agents--entry (pane)
  "PANE as a `tabulated-list' entry."
  (list (plist-get pane :id)
        (vector (format "%s:%s" (plist-get pane :session) (plist-get pane :window))
                (symbol-name (plist-get pane :kind))
                (su-agents--status-cell pane)
                (su-agents--what pane))))

(defun su-agents--groups ()
  "The panes as one group per worktree, worktrees with a Claude first.
A worktree is left out when nothing in it would show and it runs no
stack, so stray shells do not add empty groups."
  (let ((groups (seq-filter
                 (pcase-lambda (`(,_root . ,panes))
                   (or (seq-remove #'su-agents--hidden-p panes)
                       (su-agents--has-kind-p '(service device) panes)))
                 (seq-group-by (lambda (pane) (plist-get pane :root)) su-agents--panes))))
    (mapcar (pcase-lambda (`(,root . ,panes))
              (cons (su-agents--heading root panes)
                    (mapcar #'su-agents--entry
                            (sort (seq-remove #'su-agents--hidden-p panes)
                                  (lambda (a b)
                                    (su-agents--key< (su-agents--sort-key a)
                                                     (su-agents--sort-key b)))))))
            (sort groups
                  (pcase-lambda (`(,root-a . ,panes-a) `(,root-b . ,panes-b))
                    (let ((claude-a (su-agents--has-kind-p '(claude subagent) panes-a))
                          (claude-b (su-agents--has-kind-p '(claude subagent) panes-b)))
                      (if (eq (not claude-a) (not claude-b))
                          (string< (file-name-nondirectory root-a)
                                   (file-name-nondirectory root-b))
                        claude-a)))))))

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
    ;; `equal' ignores text properties, so only the text has to match
    (unless (equal groups tabulated-list-groups)
      (let ((places (mapcar (lambda (window)
                              (save-excursion
                                (goto-char (window-point window))
                                (list window (tabulated-list-get-id) (line-number-at-pos))))
                            (get-buffer-window-list nil nil t))))
        (setq tabulated-list-groups groups)
        (tabulated-list-print t)
        (pcase-dolist (`(,window ,id ,line) places)
          (set-window-point window (or (and id (su-agents--line-of id))
                                       (save-excursion
                                         (goto-char (point-min))
                                         (forward-line (1- line))
                                         (point)))))))))

(defun su-agents--pane-at-point ()
  "The row at point."
  (let ((id (or (tabulated-list-get-id) (user-error "No pane on this line"))))
    (or (su-agents--row id)
        (user-error "Pane %s is gone; g to refresh" id))))

(defun su-agents-jump ()
  "Switch tmux to the pane at point.  `prefix e' in tmux comes back."
  (interactive)
  (su-tmux-jump (plist-get (su-agents--pane-at-point) :target)))

(defun su-agents-view ()
  "Show the output of the pane at point in an Emacs buffer."
  (interactive)
  (let ((pane (su-agents--pane-at-point)))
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
  "k"   #'su-agents-kill
  "r"   #'su-agents-review
  "S"   #'su-agents-toggle-services
  "d"   #'su-agents-toggle-devices
  "t"   #'su-agents-toggle-shells
  "g"   #'su-agents-refresh)

(define-derived-mode su-agents-mode tabulated-list-mode "Agents"
  "Dashboard over the Claude sessions, services and devices in tmux.
One group per worktree; services, devices and shells are hidden until
toggled, and group headings count the hidden services and devices.
\\{su-agents-mode-map}"
  (setq tabulated-list-format [("Pane" 14 nil)
                               ("Kind" 8 nil)
                               ("Status" 12 nil)
                               ("What" 0 nil)])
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
  "Mode line text counting the agents waiting for you, or nil for none."
  (let ((waiting 0))
    (maphash (lambda (_pane session)
               (when (equal (plist-get session :status) "waiting")
                 (setq waiting (1+ waiting))))
             su-agents--sessions)
    (when (> waiting 0)
      (propertize (format " ⚑%d " waiting)
                  'face 'error
                  'help-echo "Agents waiting for you; mouse-1 opens the dashboard"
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
