;;; su-agents.el --- Dashboard over the agents and services in tmux -*- lexical-binding: t -*-
;;; Commentary:
;; One buffer listing every tmux pane worth knowing about: Claude
;; sessions with their state, cloud-scaffold services, simulated
;; devices.  Rows are grouped by worktree.  From a row you can jump to
;; the pane in tmux, view its output, send it a prompt, kill it, or open
;; the review of its worktree.
;;
;; Agent state comes from the Claude hook claude/su-agent-status.sh,
;; which writes one JSON file per pane.  Emacs watches that directory,
;; so the hook never waits for Emacs.  `su-agents-watch-mode' keeps the
;; watch and puts a count of agents waiting for you in the mode line.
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
  "Directory the Claude hook writes one status file per tmux pane into."
  :type 'directory)

(defcustom su-agents-refresh-interval 5
  "Seconds between pane refreshes while the dashboard is visible.
Agent state arrives through the status files as it changes; this only
picks up panes that were opened or closed."
  :type 'number)

(defconst su-agents-buffer-name "*agents*")

(defvar su-agents--panes nil
  "Pane plists from the last refresh, with :kind, :root and :status added.")

(defvar su-agents--watch nil
  "The `file-notify' descriptor on `su-agents-status-dir'.")

(defvar su-agents--debounce nil
  "Timer that coalesces a burst of status file events into one refresh.")

(defvar su-agents--timer nil
  "Timer that refreshes the panes while the dashboard is visible.")

(defvar su-agents-hidden-kinds '(service device shell)
  "Kinds of pane the dashboard leaves out.
Each group's heading still counts them.  Stack services and devices
run by the dozen and rarely need attention; `stack status' and `stack
device list' are the better views of those.")

;;; Model

(defconst su-agents--file-regexp "\\`\\([0-9]+\\)\\(?:-\\([[:alnum:]]+\\)\\)?\\.json\\'"
  "Status file names.
<pane>.json for a session, <pane>-<agent>.json for a subagent.")

(defun su-agents--read-json (file)
  "The plist in JSON FILE, or nil if FILE does not exist."
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (json-parse-buffer :object-type 'plist :null-object nil :array-type 'list))))

(defun su-agents--read-status (pane-id)
  "The status plist the hook last wrote for PANE-ID, or nil."
  (su-agents--read-json
   (expand-file-name (concat (string-remove-prefix "%" pane-id) ".json")
                     su-agents-status-dir)))

(defun su-agents--prune (pane-ids)
  "Delete status files of panes that are not in PANE-IDS any more.
A pane killed with its Claude in it never runs the SessionEnd hook."
  (dolist (file (directory-files su-agents-status-dir t su-agents--file-regexp))
    (string-match su-agents--file-regexp (file-name-nondirectory file))
    (unless (member (concat "%" (match-string 1 (file-name-nondirectory file))) pane-ids)
      (delete-file file))))

(defun su-agents--subagent-root (status orchestrator)
  "The worktree of the subagent in STATUS, if it is not ORCHESTRATOR's.
The worktree it started in comes first, which is set for an isolation
worktree; then those of the files it edited and directories it cd'd
into, in order, which find one it made itself."
  (seq-find (lambda (root) (not (equal root (plist-get orchestrator :root))))
            (mapcar #'su-agents--root
                    (seq-remove #'string-empty-p
                                (cons (plist-get status :start_root)
                                      (plist-get status :roots))))))

(defun su-agents--subagents (panes)
  "Rows for the subagents of the Claude PANES that have a worktree of their own.
A subagent has no pane; its row points at its orchestrator's, the
:target that jumping and sending use.  Subagents working in their
orchestrator's worktree, like reviewers and verifiers, are left out."
  (seq-keep
   (lambda (file)
     (string-match su-agents--file-regexp (file-name-nondirectory file))
     (let* ((pane-id (concat "%" (match-string 1 (file-name-nondirectory file))))
            (orchestrator (seq-find (lambda (pane) (equal (plist-get pane :id) pane-id)) panes))
            (status (su-agents--read-json file))
            (root (and orchestrator (su-agents--subagent-root status orchestrator))))
       (when root
         (list :kind 'subagent
               :id (concat pane-id "/" (plist-get status :agent))
               :target pane-id
               :root root
               :status status
               :session (plist-get orchestrator :session)
               :window (plist-get orchestrator :window)))))
   (directory-files su-agents-status-dir t "\\`[0-9]+-[[:alnum:]]+\\.json\\'")))

(defun su-agents--kind (pane)
  "What PANE runs: claude, device, service or shell."
  (cond ((equal (plist-get pane :command) "claude") 'claude)
        ((not (string-empty-p (plist-get pane :device))) 'device)
        ((plist-get pane :service) 'service)
        (t 'shell)))

(defun su-agents--root (path)
  "The worktree containing PATH, or PATH when it is in none.
Symlinks are resolved, so ~/git/x and /local/home/.../git/x match."
  (let ((root (locate-dominating-file path ".git")))
    (directory-file-name (file-truename (or root path)))))

(defun su-agents--update (panes)
  "Store PANES from tmux with their state, then redraw what shows them."
  (make-directory su-agents-status-dir t)
  (su-agents--prune (mapcar (lambda (pane) (plist-get pane :id)) panes))
  (let ((rows (mapcar (lambda (pane)
                        (let ((kind (su-agents--kind pane)))
                          (append (list :kind kind
                                        :target (plist-get pane :id)
                                        :root (su-agents--root (plist-get pane :path))
                                        :status (and (eq kind 'claude)
                                                     (su-agents--read-status (plist-get pane :id))))
                                  pane)))
                      panes)))
    (setq su-agents--panes
          (append rows (su-agents--subagents
                        (seq-filter (lambda (row) (eq (plist-get row :kind) 'claude)) rows)))))
  (force-mode-line-update t)
  (when-let* ((buffer (get-buffer su-agents-buffer-name)))
    (with-current-buffer buffer
      (su-agents--render))))

(defun su-agents-refresh ()
  "Read the panes from tmux again, asynchronously."
  (interactive)
  (su-tmux-list-panes #'su-agents--update))

(defun su-agents--state (pane)
  "PANE's agent state from its status file: working, waiting, done, error."
  (plist-get (plist-get pane :status) :state))

(defun su-agents-agents-in (root)
  "The Claude sessions and subagents whose worktree is ROOT.
Send to a row's :target: for a subagent that is its orchestrator."
  (seq-filter (lambda (row)
                (and (memq (plist-get row :kind) '(claude subagent))
                     (equal (plist-get row :root) (su-agents--root root))))
              su-agents--panes))

(defun su-agents-describe (row)
  "ROW as one short line: where it runs and what it does."
  (format "%s:%s %s" (plist-get row :session) (plist-get row :window)
          (truncate-string-to-width (su-agents--what row) 60 nil nil "…")))

;;; Dashboard

(defun su-agents--age (time)
  "How long ago TIME (epoch seconds) was, as 12s, 3m, 2h or 4d."
  (let ((seconds (- (float-time) time)))
    (cond ((< seconds 60) (format "%ds" seconds))
          ((< seconds 3600) (format "%dm" (/ seconds 60)))
          ((< seconds 86400) (format "%dh" (/ seconds 3600)))
          (t (format "%dd" (/ seconds 86400))))))

(defun su-agents--status-cell (pane)
  "The Status column for PANE."
  (pcase (plist-get pane :kind)
    ('claude
     (if-let* ((status (plist-get pane :status)))
         (let ((state (plist-get status :state)))
           (propertize (format "%s %s" state (su-agents--age (plist-get status :time)))
                       'face (pcase state
                               ("waiting" 'error)
                               ("working" 'warning)
                               ("error" 'error)
                               (_ 'success))))
       "-"))
    ('subagent
     (let ((status (plist-get pane :status)))
       (propertize (format "%s %s" (plist-get status :state)
                           (su-agents--age (plist-get status :time)))
                   'face (if (equal (plist-get status :state) "done") 'success 'warning))))
    ((or 'service 'device) "running")
    (_ "")))

(defun su-agents--what (pane)
  "The What column for PANE: the task, service or device it runs."
  (pcase (plist-get pane :kind)
    ;; Claude prefixes its title with a spinner or a ✳
    ('claude (replace-regexp-in-string "\\`[^[:alnum:]]+ " "" (plist-get pane :title)))
    ('subagent (let ((status (plist-get pane :status)))
                 (string-join (delq nil (list (plist-get status :type)
                                              (plist-get status :summary)))
                              ": ")))
    ('device (plist-get pane :device))
    ('service (plist-get pane :service))
    (_ (plist-get pane :title))))

(defconst su-agents--kinds '(claude subagent service device shell)
  "Every kind of pane, in the order a group lists them.")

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
  "Redraw the dashboard from `su-agents--panes', keeping each window on its row.
`tabulated-list-print' only restores the buffer's point.  A window
that is not selected, such as the dashboard while the minibuffer reads
a prompt, has its own point, which the redraw would reset to the top."
  (let ((rows (mapcar (lambda (window)
                        (cons window (save-excursion
                                       (goto-char (window-point window))
                                       (tabulated-list-get-id))))
                      (get-buffer-window-list nil nil t))))
    (setq tabulated-list-groups (su-agents--groups))
    (tabulated-list-print t)
    (pcase-dolist (`(,window . ,id) rows)
      (when-let* ((pos (and id (su-agents--line-of id))))
        (set-window-point window pos)))))

(defun su-agents--pane-at-point ()
  "The pane plist of the dashboard row at point."
  (let ((id (or (tabulated-list-get-id) (user-error "No pane on this line"))))
    (or (seq-find (lambda (pane) (equal (plist-get pane :id) id)) su-agents--panes)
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
  (su-tmux-send pane-id text))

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

(defun su-agents--branch (root)
  "The branch checked out in worktree ROOT, or nil on a detached HEAD."
  (let ((branch (string-trim (shell-command-to-string
                              (format "git -C %s branch --show-current 2>/dev/null"
                                      (shell-quote-argument root))))))
    (unless (string-empty-p branch) branch)))

(defun su-agents--session-id (pane-id)
  "The id of the Claude session in PANE-ID, from Claude's own registry.
Claude keeps ~/.claude/sessions/<pid>.json for each session, with the
tmux pane it runs in as session:@window.%pane.  A pane can have files
from earlier sessions too; the most recently updated one is current."
  (plist-get
   (seq-reduce (lambda (best file)
                 (let ((session (su-agents--read-json file)))
                   (if (and (string-suffix-p (concat "." pane-id) (or (plist-get session :tmux) ""))
                            (or (null best)
                                (> (plist-get session :updatedAt) (plist-get best :updatedAt))))
                       session
                     best)))
               (directory-files (expand-file-name "~/.claude/sessions") t "\\`[0-9]+\\.json\\'")
               nil)
   :sessionId))

(defconst su-agents--edits-filter
  "fromjson? | select(.type == \"assistant\") | .message.content[]?
   | select(.type == \"tool_use\" and (.name | test(\"^(Edit|Write|NotebookEdit)$\")))
   | [(input_filename | ltrimstr(\"agent-\") | rtrimstr(\".jsonl\")),
      (.input.file_path // .input.notebook_path)]
   | @tsv"
  "jq filter over raw transcript lines: each file edit as agent<TAB>path.
Lines are read raw and parsed with fromjson?, so the half-written last
line of a running subagent's transcript is skipped instead of failing.")

(defun su-agents--session-prs (session-id)
  "The worktrees the subagents of SESSION-ID edited files in, newest first.
Each is (ROOT . META), META being the .meta.json plist of the latest
subagent that edited there.  Read from the transcripts, so it covers
subagents that ran before the status hook was installed."
  (when-let* ((dir (car (file-expand-wildcards
                         (expand-file-name (format "~/.claude/projects/*/%s/subagents"
                                                   session-id))))))
    (let* ((default-directory (file-name-as-directory dir))
           ;; Newest transcript first, so the first agent seen in a worktree is its latest
           (transcripts (sort (directory-files dir nil "\\`agent-.*\\.jsonl\\'")
                              (lambda (a b) (file-newer-than-file-p a b))))
           (latest (make-hash-table :test 'equal))
           roots)
      (dolist (line (and transcripts
                         (apply #'process-lines "jq" "-R" "-r" su-agents--edits-filter transcripts)))
        (pcase-let* ((`(,agent ,path) (split-string line "\t"))
                     (directory (file-name-directory path)))
          ;; Worktrees removed since, and edits outside any repository, are not PRs
          (when (and (file-directory-p directory) (locate-dominating-file directory ".git"))
            (let ((root (su-agents--root directory)))
              (unless (gethash root latest)
                (puthash root agent latest)
                (push root roots))))))
      (mapcar (lambda (root)
                (cons root (su-agents--read-json
                            (format "agent-%s.meta.json" (gethash root latest)))))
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
          (session (su-agents--session-id (plist-get row :id))))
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

(defun su-agents-live-p (row)
  "Non-nil if the pane ROW sends to is still in tmux."
  (seq-some (lambda (pane) (equal (plist-get pane :id) (plist-get row :target)))
            su-agents--panes))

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
toggled, and each group's heading counts what it hides.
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

(defun su-agents--schedule-refresh (&rest _)
  "Refresh shortly, folding a burst of status file events into one refresh."
  (unless (timerp su-agents--debounce)
    (setq su-agents--debounce
          (run-with-timer 0.3 nil (lambda ()
                                    (setq su-agents--debounce nil)
                                    (su-agents-refresh))))))

(defun su-agents--tick ()
  "Refresh the panes if the dashboard is on screen."
  (when-let* ((buffer (get-buffer su-agents-buffer-name)))
    (when (get-buffer-window buffer t)
      (su-agents-refresh))))

(defun su-agents--mode-line ()
  "Mode line text counting the agents waiting for you, or nil for none."
  (let ((waiting (seq-count (lambda (pane) (equal (su-agents--state pane) "waiting"))
                            su-agents--panes)))
    (when (> waiting 0)
      (propertize (format " ⚑%d " waiting)
                  'face 'error
                  'help-echo "Agents waiting for you; mouse-1 opens the dashboard"
                  'mouse-face 'mode-line-highlight
                  'local-map (make-mode-line-mouse-map 'mouse-1 #'su-agents)))))

(defconst su-agents--mode-line-entry '(:eval (su-agents--mode-line)))

;;;###autoload
(define-minor-mode su-agents-watch-mode
  "Track agent state from the Claude hook.
Also counts the agents waiting for you in the mode line."
  :global t
  (when su-agents--watch
    (file-notify-rm-watch su-agents--watch)
    (setq su-agents--watch nil))
  (when (timerp su-agents--timer)
    (cancel-timer su-agents--timer))
  (setq global-mode-string (delete su-agents--mode-line-entry global-mode-string))
  (when su-agents-watch-mode
    (make-directory su-agents-status-dir t)
    (setq su-agents--watch
          (file-notify-add-watch su-agents-status-dir '(change)
                                 #'su-agents--schedule-refresh))
    (setq su-agents--timer
          (run-with-timer su-agents-refresh-interval su-agents-refresh-interval
                          #'su-agents--tick))
    (push su-agents--mode-line-entry global-mode-string)
    (su-agents-refresh)))

(provide 'su-agents)
;;; su-agents.el ends here
