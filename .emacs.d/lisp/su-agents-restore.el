;;; su-agents-restore.el --- Bring the Claude sessions back after a reboot -*- lexical-binding: t -*-
;;; Commentary:
;; Keeps a record of every Claude session the dashboard has seen live:
;; its session id, directory, name, and the tmux session, window and
;; pane it ran in.  After a reboot, `su-agents-restore' lists those that
;; no longer run, restores the tmux layout with tmux-resurrect, and runs
;; `claude --resume <id>' in each chosen session's pane again.
;;
;; The record is kept up to date on every re-read of agent state, so
;; there is nothing to remember to save.  A reboot ends every session at
;; once, and Emacs may see them end one by one before it goes down
;; itself, so an ended session is never dropped from the record: it is
;; stamped with when it ended, and the restore list ticks the sessions
;; that ended together last.  Sessions you closed earlier are listed
;; unticked.
;;
;; tmux-resurrect saves the layout, and the pane indices it restores
;; are the ones recorded here, so each session finds its pane again.  A
;; layout save runs when a session appears or moves, never within
;; `su-agents-restore-quiet-after' of a session ending, so the dying
;; panes of a shutdown cannot overwrite the last good save.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'su-tmux)
(require 'su-agents)

(defgroup su-agents-restore nil
  "Bring the Claude sessions back after a reboot."
  :group 'su-agents)

(defcustom su-agents-restore-file
  (expand-file-name "su-agents/sessions.json"
                    (or (getenv "XDG_STATE_HOME") "~/.local/state"))
  "File the record of Claude sessions is kept in."
  :type 'file)

(defcustom su-agents-restore-resurrect-dir
  (expand-file-name "~/.tmux/plugins/tmux-resurrect/scripts")
  "Directory with tmux-resurrect's save.sh and restore.sh."
  :type 'directory)

(defcustom su-agents-restore-layout-dir
  (expand-file-name "tmux/resurrect" (or (getenv "XDG_DATA_HOME") "~/.local/share"))
  "Directory tmux-resurrect writes its saves and its last link in."
  :type 'directory)

(defcustom su-agents-restore-quiet-after 120
  "Seconds after a session ends during which the tmux layout is not saved."
  :type 'number)

(defcustom su-agents-restore-together 300
  "Sessions that ended within this many seconds of the last are ticked."
  :type 'number)

(defcustom su-agents-restore-keep-days 14
  "Days an ended session stays in the record."
  :type 'number)

(defconst su-agents-restore--shells '("zsh" "bash" "sh" "fish")
  "Pane commands that mean a pane runs nothing but its shell.")

(defvar su-agents-restore--entries 'unread
  "The record, a list of plists with :id, :cwd, :name, :session, :window,
:window-name, :pane and :ended, or `unread' before the file is read.")

;;; The record

(defun su-agents-restore--read ()
  "The record from `su-agents-restore-file', or nil if there is none."
  (when (file-exists-p su-agents-restore-file)
    (with-temp-buffer
      (insert-file-contents su-agents-restore-file)
      (append (json-parse-buffer :object-type 'plist :null-object nil :array-type 'array)
              nil))))

(defun su-agents-restore--entries ()
  "The record, read from its file the first time."
  (when (eq su-agents-restore--entries 'unread)
    (setq su-agents-restore--entries (su-agents-restore--read)))
  su-agents-restore--entries)

(defun su-agents-restore--write (entries)
  "Store ENTRIES as the record, in memory and in its file, atomically."
  (setq su-agents-restore--entries entries)
  (make-directory (file-name-directory su-agents-restore-file) t)
  (let ((temp (concat su-agents-restore-file ".tmp")))
    (with-temp-file temp
      ;; `json-serialize' would write an empty field as {}
      (insert (json-serialize
               (vconcat (mapcar (lambda (entry)
                                  (cl-loop for (key value) on entry by #'cddr
                                           append (list key (or value :null))))
                                entries)))))
    (rename-file temp su-agents-restore-file t)))

(defun su-agents-restore--live ()
  "The live Claude sessions as record entries, and whether any lacks a tmux row.
Returns (ENTRIES . MISSING).  A session the last tmux listing does not
have yet is left out of ENTRIES."
  (let (entries missing)
    (maphash (lambda (pane-id session)
               (if-let* ((pane (seq-find (lambda (pane) (equal (plist-get pane :id) pane-id))
                                         su-agents--tmux)))
                   (push (list :id (plist-get session :sessionId)
                               :cwd (plist-get session :cwd)
                               :name (or (plist-get session :name) (plist-get pane :title))
                               :session (plist-get pane :session)
                               :window (plist-get pane :window)
                               :window-name (plist-get pane :window-name)
                               :pane (plist-get pane :pane)
                               :ended nil)
                         entries)
                 (setq missing t)))
             su-agents--sessions)
    (cons entries missing)))

(defun su-agents-restore--place (entry)
  "Where ENTRY ran, as the plist values that must match for it not to have moved."
  (mapcar (lambda (key) (plist-get entry key)) '(:session :window :window-name :pane :name)))

(defun su-agents-restore-record ()
  "Bring the record up to date with the live sessions.
Run from `su-agents-reread-hook'.  Saves the tmux layout too when a
session appeared or moved, unless one ended lately."
  (pcase-let* ((`(,live . ,missing) (su-agents-restore--live))
               (now (float-time))
               (saved (su-agents-restore--entries))
               (live-ids (mapcar (lambda (entry) (plist-get entry :id)) live))
               (grew-or-moved nil)
               (entries
                (sort
                 (append
                 (mapcar (lambda (entry)
                           (let ((old (seq-find (lambda (old) (equal (plist-get old :id) (plist-get entry :id)))
                                                saved)))
                             (unless (and old (not (plist-get old :ended))
                                          (equal (su-agents-restore--place old)
                                                 (su-agents-restore--place entry)))
                               (setq grew-or-moved t))
                             entry))
                         live)
                 (seq-keep (lambda (old)
                             (cond ((member (plist-get old :id) live-ids) nil)
                                   ;; Its pane is not listed yet; keep it as it was
                                   ((and missing (not (plist-get old :ended))) old)
                                   ((plist-get old :ended)
                                    (and (< (- now (plist-get old :ended))
                                            (* su-agents-restore-keep-days 86400))
                                         old))
                                   (t (plist-put (copy-sequence old) :ended now))))
                           saved))
                 ;; One order, so an unchanged record compares equal and is not rewritten
                 (lambda (a b) (string< (plist-get a :id) (plist-get b :id))))))
    ;; A session the listing lacks: list tmux again, which re-reads and records it
    (when missing
      (su-agents-refresh))
    (unless (equal entries saved)
      (su-agents-restore--write entries))
    (when (and grew-or-moved
               (not (seq-some (lambda (entry)
                                (and (plist-get entry :ended)
                                     (< (- now (plist-get entry :ended)) su-agents-restore-quiet-after)))
                              entries)))
      (su-agents-restore--save-layout))))

(defun su-agents-restore--save-layout ()
  "Save the tmux layout with tmux-resurrect, in the background."
  (let ((script (expand-file-name "save.sh" su-agents-restore-resurrect-dir)))
    (when (file-executable-p script)
      (call-process "tmux" nil 0 nil "run-shell" "-b" (concat (shell-quote-argument script) " quiet")))))

(defun su-agents-save ()
  "Record the live Claude sessions and save the tmux layout now."
  (interactive)
  (su-agents-restore-record)
  (su-agents-restore--save-layout)
  (message "Saved %d Claude sessions and the tmux layout"
           (seq-count (lambda (entry) (not (plist-get entry :ended)))
                      (su-agents-restore--entries))))

;;; Restoring

(defun su-agents-restore--ended (entry)
  "When ENTRY's session ended, in epoch seconds.
One never seen to end, because Emacs went down first, ended when the
record was last written."
  (or (plist-get entry :ended)
      (float-time (file-attribute-modification-time (file-attributes su-agents-restore-file)))))

(defun su-agents-restore--layout-before (time)
  "The newest tmux-resurrect save written before TIME, or nil.
Saves after it are of the layout after the reboot: `W', or a session
started then, writes one, and resurrect's own last points at it."
  (car (sort (seq-filter (lambda (file)
                           (< (float-time (file-attribute-modification-time (file-attributes file)))
                              time))
                         (directory-files su-agents-restore-layout-dir t
                                          "\\`tmux_resurrect_.*\\.txt\\'"))
             #'file-newer-than-file-p)))

(defun su-agents-restore--client-session ()
  "The tmux session the selected frame's client shows, or nil outside tmux."
  (let ((tty (terminal-name (frame-terminal))))
    (when (and tty (string-prefix-p "/dev/" tty))
      (ignore-errors (su-tmux--run "display-message" "-p" "-c" tty "#{session_name}")))))

(defun su-agents-restore--adopt-session (entries)
  "Rename the client's tmux session to ENTRIES' session, if it is a stand-in.
A plain `tmux' after a reboot names its session 0.  Restoring the
layout would then make the saved session beside it and switch the
client there, onto an empty window, as if tmux ran inside tmux.
Renamed, the layout is restored into the session you are in, and the
Emacs window keeps its place in it."
  (let ((names (delete-dups (mapcar (lambda (entry) (plist-get entry :session)) entries)))
        (current (su-agents-restore--client-session)))
    (when (and current (string-match-p "\\`[0-9]+\\'" current)
               (= (length names) 1)
               (not (zerop (call-process "tmux" nil nil nil "has-session" "-t" (concat "=" (car names))))))
      (su-tmux--run "rename-session" "-t" (concat "=" current) (car names)))))

(defun su-agents-restore--candidates ()
  "The recorded sessions that do not run now, latest ended first.
Each is (ENTRY . TICKED): ticked if it ended together with the last,
and its directory still exists."
  (let* ((running (let (ids)
                    (maphash (lambda (_ session) (push (plist-get session :sessionId) ids))
                             su-agents--sessions)
                    ids))
         (gone (seq-remove (lambda (entry) (member (plist-get entry :id) running))
                           (su-agents-restore--entries)))
         (ended #'su-agents-restore--ended)
         (latest (and gone (apply #'max (mapcar ended gone)))))
    (mapcar (lambda (entry)
              (cons entry (and (>= (funcall ended entry) (- latest su-agents-restore-together))
                               (file-directory-p (plist-get entry :cwd)))))
            (sort gone (lambda (a b) (> (funcall ended a) (funcall ended b)))))))

(defun su-agents-restore--panes ()
  "Every tmux pane as (SESSION WINDOW PANE COMMAND PATH PANE-ID PID)."
  (mapcar (lambda (line) (split-string line "\t"))
          (split-string (su-tmux--run "list-panes" "-a" "-F"
                                      (string-join '("#{session_name}" "#{window_index}" "#{pane_index}"
                                                     "#{pane_current_command}" "#{pane_current_path}"
                                                     "#{pane_id}" "#{pane_pid}")
                                                   "\t"))
                        "\n" t)))

(defun su-agents-restore--pane-for (entry panes used)
  "The id of the pane in PANES to resume ENTRY in, or nil to make one.
That is the pane at ENTRY's saved place if it runs only a shell in
ENTRY's directory and is not in USED."
  (when-let* ((pane (seq-find (pcase-lambda (`(,session ,window ,index . ,_))
                                (and (equal session (plist-get entry :session))
                                     (equal window (plist-get entry :window))
                                     (equal index (plist-get entry :pane))))
                              panes)))
    (pcase-let ((`(,_ ,_ ,_ ,command ,path ,id . ,_) pane))
      (and (member command su-agents-restore--shells)
           (equal (file-truename path) (file-truename (plist-get entry :cwd)))
           (not (member id used))
           id))))

(defun su-agents-restore--new-pane (entry)
  "Make a tmux window for ENTRY in its session and directory; return its pane id."
  (let ((session (plist-get entry :session))
        (name (or (plist-get entry :window-name) "claude"))
        (cwd (plist-get entry :cwd)))
    (if (zerop (call-process "tmux" nil nil nil "has-session" "-t" (concat "=" session)))
        (su-tmux--run "new-window" "-d" "-P" "-F" "#{pane_id}"
                      "-t" (concat "=" session ":") "-n" name "-c" cwd)
      (su-tmux--run "new-session" "-d" "-P" "-F" "#{pane_id}"
                    "-s" session "-n" name "-c" cwd))))

(defun su-agents-restore--resume (entries)
  "Run `claude --resume' for each of ENTRIES in its pane, or in a new window.
Returns the ids of the panes it resumed in."
  (let ((panes (su-agents-restore--panes))
        used)
    (dolist (entry entries)
      (let ((pane (or (su-agents-restore--pane-for entry panes used)
                      (su-agents-restore--new-pane entry))))
        (push pane used)
        (su-tmux--run "send-keys" "-t" pane "-l" (concat "claude --resume " (plist-get entry :id)))
        (su-tmux--run "send-keys" "-t" pane "Enter")))
    (message "Resumed %d Claude session%s" (length entries) (if (cdr entries) "s" ""))
    (su-agents-refresh)
    used))

(defun su-agents-restore--window-names ()
  "Every tmux window's id and name, as (ID . NAME)."
  (mapcar (lambda (line) (let ((fields (split-string line "\t"))) (cons (car fields) (cadr fields))))
          (split-string (su-tmux--run "list-windows" "-a" "-F" "#{window_id}\t#{window_name}") "\n" t)))

(defun su-agents-restore--claude-places (layout)
  "The places in resurrect save LAYOUT that ran Claude, as SESSION:WINDOW.PANE."
  (with-temp-buffer
    (insert-file-contents layout)
    (seq-keep (lambda (line)
                (let ((fields (split-string line "\t")))
                  ;; pane, session, window, active, flags, pane index, title, :dir,
                  ;; pane active, command, :full command.  The command is set
                  ;; whether Claude ran under a shell or as the pane itself.
                  (and (equal (nth 0 fields) "pane")
                       (equal (nth 9 fields) "claude")
                       (format "%s:%s.%s" (nth 1 fields) (nth 2 fields) (nth 5 fields)))))
              (split-string (buffer-string) "\n" t))))

(defun su-agents-restore--close-leftovers (layout before used)
  "Close the panes the restore of LAYOUT made for Claude but resumed nothing in.
A session that runs now elsewhere, one you did not tick, or one whose
pane another session took, leaves its saved place an empty shell.
Only panes not in BEFORE, the pane ids from before the restore, and not
in USED, those resumed in, are closed, and only if their shell runs
nothing."
  (let ((places (su-agents-restore--claude-places layout)))
    (pcase-dolist (`(,session ,window ,index ,command ,_ ,id ,pid) (su-agents-restore--panes))
      (when (and (member (format "%s:%s.%s" session window index) places)
                 (not (member id before))
                 (not (member id used))
                 (member command su-agents-restore--shells)
                 (not (zerop (call-process "pgrep" nil nil nil "-P" pid))))
        (su-tmux--run "kill-pane" "-t" id)))))

(defun su-agents-restore--run (entries)
  "Restore the tmux layout with tmux-resurrect, then resume ENTRIES.
The layout is the newest save from before ENTRIES ended, made the one
resurrect restores by pointing its last link there.  tmux-resurrect is
told never to overwrite: with only one pane open, as after a reboot,
it would otherwise replace that pane, the one this Emacs frame runs in.
It also renames windows that exist already to their saved names, so
those names are put back afterwards; and panes it makes for Claude
sessions that are not resumed there are closed."
  (let ((script (expand-file-name "restore.sh" su-agents-restore-resurrect-dir))
        (layout (su-agents-restore--layout-before
                 (apply #'min (mapcar #'su-agents-restore--ended entries)))))
    (su-agents-restore--adopt-session entries)
    (if (not (and layout (file-executable-p script)))
        (su-agents-restore--resume entries)
      (let ((names (su-agents-restore--window-names))
            (before (mapcar (lambda (pane) (nth 5 pane)) (su-agents-restore--panes))))
        (make-symbolic-link (file-name-nondirectory layout)
                            (expand-file-name "last" su-agents-restore-layout-dir) t)
        (su-tmux--run "set-option" "-g" "@resurrect-never-overwrite" "on")
        (message "Restoring the tmux layout...")
        (make-process
         :name "su-agents-resurrect"
         :noquery t
         :connection-type 'pipe
         :buffer nil
         :command (list "tmux" "run-shell" script)
         :sentinel (lambda (process _event)
                     (unless (process-live-p process)
                       (unless (zerop (process-exit-status process))
                         (message "tmux-resurrect restore failed; resuming in new windows"))
                       (pcase-dolist (`(,id . ,name) names)
                         (ignore-errors (su-tmux--run "rename-window" "-t" id name)))
                       (su-agents-restore--close-leftovers
                        layout before (su-agents-restore--resume entries)))))))))

(defconst su-agents-restore--help
  "x or RET  restore the layout and resume the ticked (R) sessions    m tick    u untick    q quit"
  "The keys of the restore buffer, shown under the list.")

(defvar-local su-agents-restore--list nil
  "The candidates this restore buffer offers, as (ENTRY . TICKED).")

(defun su-agents-restore--print ()
  "Fill the restore buffer from `su-agents-restore--list'."
  (setq tabulated-list-entries
        (mapcar (pcase-lambda (`(,entry . ,ticked))
                  (list (plist-get entry :id)
                        (vector (if ticked "R" "")
                                (or (plist-get entry :name) "")
                                (abbreviate-file-name (plist-get entry :cwd))
                                (format "%s:%s.%s" (plist-get entry :session)
                                        (plist-get entry :window) (plist-get entry :pane))
                                (if (plist-get entry :ended)
                                    (format-time-string "%a %H:%M" (plist-get entry :ended))
                                  "-"))))
                su-agents-restore--list))
  (tabulated-list-print t)
  (save-excursion
    (goto-char (point-max))
    (let ((inhibit-read-only t))
      (insert "\n " (propertize su-agents-restore--help 'face 'shadow) "\n"))))

(defun su-agents-restore--tick (ticked)
  "Set the candidate at point to TICKED and move to the next line."
  (when-let* ((id (tabulated-list-get-id)))
    (setcdr (seq-find (lambda (candidate) (equal (plist-get (car candidate) :id) id))
                      su-agents-restore--list)
            ticked)
    (su-agents-restore--print)
    (forward-line 1)))

(defun su-agents-restore-mark ()
  "Tick the session at point for restoring."
  (interactive)
  (su-agents-restore--tick t))

(defun su-agents-restore-unmark ()
  "Untick the session at point."
  (interactive)
  (su-agents-restore--tick nil))

(defun su-agents-restore-execute ()
  "Restore the tmux layout and resume the ticked sessions."
  (interactive)
  (let ((entries (mapcar #'car (seq-filter #'cdr su-agents-restore--list))))
    (unless entries
      (user-error "No session ticked; m ticks the one at point"))
    (when (y-or-n-p (format "Restore the tmux layout and resume %d session%s? "
                            (length entries) (if (cdr entries) "s" "")))
      (quit-window t)
      (su-agents-restore--run entries))))

(defvar-keymap su-agents-restore-mode-map
  :parent tabulated-list-mode-map
  "m" #'su-agents-restore-mark
  "u" #'su-agents-restore-unmark
  "x" #'su-agents-restore-execute
  "RET" #'su-agents-restore-execute)

(define-derived-mode su-agents-restore-mode tabulated-list-mode "Agents-Restore"
  "The Claude sessions that ran before and do not now.
R marks those to resume: those that ended together last, as at a
reboot, whose directory still exists.  m ticks the line, u unticks
it, x or RET restores the tmux layout with tmux-resurrect and resumes
the ticked sessions in their panes, or in new windows where their
pane is gone.  The layout is the last one saved before they ended.
If your tmux session has a default name like 0 and theirs is gone,
yours is renamed to theirs first, so everything comes back in the
session you are in.
\\{su-agents-restore-mode-map}"
  (setq tabulated-list-format [("R" 1 nil)
                               ("Name" 36 nil)
                               ("Directory" 40 nil)
                               ("Pane" 10 nil)
                               ("Ended" 0 nil)])
  (setq tabulated-list-padding 1)
  (tabulated-list-init-header))

;;;###autoload
(defun su-agents-restore ()
  "List the Claude sessions that ran before and do not now, to resume them."
  (interactive)
  (let ((candidates (su-agents-restore--candidates)))
    (unless candidates
      (user-error "Every recorded Claude session is running"))
    (with-current-buffer (get-buffer-create "*agents restore*")
      (su-agents-restore-mode)
      (setq su-agents-restore--list candidates)
      (su-agents-restore--print)
      (goto-char (point-min))
      (pop-to-buffer-same-window (current-buffer)))))

(add-hook 'su-agents-reread-hook #'su-agents-restore-record)
(keymap-set su-agents-mode-map "R" #'su-agents-restore)
(keymap-set su-agents-mode-map "W" #'su-agents-save)

(provide 'su-agents-restore)
;;; su-agents-restore.el ends here
