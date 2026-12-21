;;; su-review.el --- Local review comments on a worktree's diff -*- lexical-binding: t -*-
;;; Commentary:
;; GitHub-style review of an agent's work without leaving Emacs.
;; `su-review' opens a Magit diff of the working tree against the
;; merge-base with origin's default branch, so it shows committed and
;; uncommitted changes together.  On a diff line, c writes a comment,
;; which is shown under that line.  S submits the review: it sends
;; `/address-review <comments file> <worktree>' to the Claude that owns
;; the work, which answers each comment in the same file.  Its replies
;; show up as they are written.
;;
;; Comments live in <git dir>/agent-review/<branch>.org.  The git dir is
;; per worktree and outside the working tree, so the file is never
;; committed and never shows in the diff.  Each comment is one top-level
;; heading:
;;
;;   * OPEN src/Foo.scala:42
;;   :PROPERTIES:
;;   :ID: 3
;;   :PATH: src/Foo.scala
;;   :SIDE: new
;;   :LINE: 42
;;   :SHA: <HEAD when written>
;;   :LINE_TEXT: <the line's text when written>
;;   :END:
;;     The comment, indented.
;;   ** claude
;;     A reply, indented.
;;
;; States are OPEN, ADDRESSED (the agent answered) and RESOLVED (only
;; you set this).  A comment whose line no longer has the text it was
;; written on is shown as outdated at the top of the diff instead of
;; being moved to a guess.
;;
;;; Code:

(require 'filenotify)
(require 'magit)
(require 'org)
(require 'su-agents)
(require 'su-tmux)

(defgroup su-review nil
  "Local review comments on a worktree's diff."
  :group 'tools)

(defface su-review-open '((t :inherit warning :weight bold))
  "Heading of a comment the agent has not answered.")

(defface su-review-addressed '((t :inherit success :weight bold))
  "Heading of a comment the agent has answered.")

(defface su-review-thread '((t :inherit font-lock-doc-face))
  "Text of a comment thread.")

(defvar-local su-review--root nil "Worktree this review buffer shows.")
(defvar-local su-review--recipient nil "Dashboard row the review was opened from.")
(defvar-local su-review--base nil "Commit the review diffs against.")
(defvar-local su-review--file nil "Org file with this review's comments.")
(defvar-local su-review--watch nil "`file-notify' descriptor on the comments.")
(defvar-local su-review--overlays nil "Overlays showing the comments.")
(defvar-local su-review--pending nil
  "Timer of a redraw due to a comments file change, or t if the redraw
waits until the buffer is on screen again.")

;;; The comments file

(defun su-review--comment-file ()
  "The comments file for the branch checked out in `default-directory'.
On a detached HEAD, as agents often leave their worktrees, it is
detached.org.  The git dir is per worktree, so that is still one
file per worktree."
  (expand-file-name (concat "agent-review/" (or (magit-get-current-branch) "detached") ".org")
                    (magit-gitdir)))

(defun su-review--thread-text ()
  "The comment and its replies under the heading at point."
  (save-excursion
    (let ((end (save-excursion (org-end-of-subtree t t) (point))))
      (org-end-of-meta-data t)
      (string-trim-right (buffer-substring-no-properties (point) end)))))

(defmacro su-review--with-file (file &rest body)
  "Run BODY in a buffer with FILE's text in Org mode, with no hooks run."
  (declare (indent 1))
  `(with-temp-buffer
     (when (file-exists-p ,file)
       (insert-file-contents ,file))
     (delay-mode-hooks (org-mode))
     ,@body))

(defun su-review--read (file)
  "Every comment in FILE as a plist."
  (su-review--with-file file
    (org-map-entries
     (lambda ()
       (list :id (org-entry-get nil "ID")
             :state (org-get-todo-state)
             :file (org-entry-get nil "PATH")
             :side (org-entry-get nil "SIDE")
             :line (string-to-number (org-entry-get nil "LINE"))
             :line-text (org-entry-get nil "LINE_TEXT")
             :thread (su-review--thread-text)))
     "LEVEL=1")))

(defun su-review--indent (text)
  "TEXT with every line indented, so no line can start an Org heading."
  (replace-regexp-in-string "^" "  " (string-trim text)))

(defun su-review--edit (file id function)
  "Call FUNCTION at the heading of comment ID in FILE, then save FILE."
  (su-review--with-file file
    (goto-char (or (org-find-property "ID" id)
                   (error "No comment %s in %s" id file)))
    (funcall function)
    (write-region nil nil file nil 'silent)))

(defun su-review--add (file comment text)
  "Append COMMENT (file, side, line, line text) with TEXT to FILE."
  (make-directory (file-name-directory file) t)
  (su-review--with-file file
    (when (= (point-min) (point-max))
      (insert "#+TODO: OPEN ADDRESSED | RESOLVED\n"))
    (let ((id (1+ (apply #'max 0 (mapcar #'string-to-number
                                         (org-property-values "ID"))))))
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (pcase-let ((`(,path ,side ,line ,line-text) comment))
        (insert (format "* OPEN %s:%d\n:PROPERTIES:\n:ID: %d\n:PATH: %s\n:SIDE: %s\n:LINE: %d\n:SHA: %s\n:LINE_TEXT: %s\n:END:\n%s\n"
                        path line id path side line (magit-rev-parse "HEAD")
                        (string-trim line-text) (su-review--indent text)))))
    (write-region nil nil file nil 'silent)))

;;; Diff positions

(defun su-review--hunk-lines (hunk)
  "Each line of HUNK's body as (POSITION SIDE LINE).
Added and context lines are numbered on the new side, removed lines
on the old side, as GitHub does."
  (let ((old (car (oref hunk from-range)))
        (new (car (oref hunk to-range)))
        lines)
    (save-excursion
      (goto-char (oref hunk content))
      (while (< (point) (oref hunk end))
        (pcase (char-after)
          (?+ (push (list (point) "new" new) lines)
              (setq new (1+ new)))
          (?- (push (list (point) "old" old) lines)
              (setq old (1+ old)))
          (?\s (push (list (point) "new" new) lines)
               (setq new (1+ new) old (1+ old))))
        (forward-line 1)))
    (nreverse lines)))

(defun su-review--plain-hunk-p (section)
  "Non-nil if SECTION is a hunk of an ordinary, not combined, diff."
  (and (magit-section-match 'hunk section)
       (not (oref section combined))))

(defun su-review--line-text (pos)
  "The text of the diff line at POS, without its +, - or space prefix."
  (save-excursion
    (goto-char pos)
    (buffer-substring-no-properties (1+ pos) (line-end-position))))

(defun su-review--diff-lines ()
  "Map (FILE SIDE TEXT) to the (LINE . POSITION) of each diff line with it.
Keyed on the trimmed text, so a comment follows its line when edits
above it move it."
  (let ((table (make-hash-table :test 'equal)))
    (magit-map-sections
     (lambda (section)
       (when (su-review--plain-hunk-p section)
         (let ((file (oref (oref section parent) value)))
           (pcase-dolist (`(,pos ,side ,line) (su-review--hunk-lines section))
             (push (cons line pos)
                   (gethash (list file side (string-trim (su-review--line-text pos)))
                            table)))))))
    table))

(defun su-review--locate (comment lines)
  "Where COMMENT's line is in the diff LINES: the position, or nil.
Of the lines with the comment's text in its file, the nearest to the
line number it was written on."
  (let ((line (plist-get comment :line)))
    (cdr (seq-reduce (lambda (best candidate)
                       (if (or (null best)
                               (< (abs (- (car candidate) line)) (abs (- (car best) line))))
                           candidate
                         best))
                     (gethash (list (plist-get comment :file) (plist-get comment :side)
                                    (plist-get comment :line-text))
                              lines)
                     nil))))

(defun su-review--line-at-point ()
  "The diff line at point as (FILE SIDE LINE TEXT)."
  (let ((section (magit-current-section))
        (pos (line-beginning-position)))
    (pcase (and (su-review--plain-hunk-p section)
                (assoc pos (su-review--hunk-lines section)))
      (`(,_ ,side ,line)
       (list (oref (oref section parent) value) side line (su-review--line-text pos)))
      (_ (user-error "Put point on a changed or context line of a hunk")))))

;;; Showing the comments

(defun su-review--thread-string (comment &optional where)
  "COMMENT as the block shown in the diff, headed by WHERE if given."
  (let* ((state (plist-get comment :state))
         (bar (propertize "  ┃ " 'face (if (equal state "OPEN")
                                           'su-review-open
                                         'su-review-addressed))))
    (concat
     bar (propertize (format "%s #%s" state (plist-get comment :id))
                     'face (if (equal state "OPEN") 'su-review-open 'su-review-addressed))
     (if where (concat "  " where) "")
     "\n"
     (mapconcat (lambda (line) (concat bar (propertize line 'face 'su-review-thread) "\n"))
                (split-string (plist-get comment :thread) "\n")
                ""))))

(defun su-review--show-at (pos string ids)
  "Show STRING before the line after the one at POS, tagged with comment IDS."
  (let* ((at (save-excursion (goto-char pos) (min (point-max) (1+ (line-end-position)))))
         (overlay (make-overlay at at)))
    (overlay-put overlay 'before-string string)
    (overlay-put overlay 'su-review-ids ids)
    (push overlay su-review--overlays)))

(defun su-review--render ()
  "Show every comment that is not resolved in this diff."
  (mapc #'delete-overlay su-review--overlays)
  (setq su-review--overlays nil)
  (let ((lines (su-review--diff-lines))
        outdated)
    (dolist (comment (su-review--read su-review--file))
      (unless (equal (plist-get comment :state) "RESOLVED")
        (if-let* ((pos (su-review--locate comment lines)))
            (su-review--show-at pos (su-review--thread-string comment)
                                (list (plist-get comment :id)))
          (push comment outdated))))
    (when outdated
      (setq outdated (nreverse outdated))
      (su-review--show-at
       (point-min)
       (concat (propertize "  Outdated: the line these are on changed, or is not in this diff\n"
                           'face 'bold)
               (mapconcat (lambda (comment)
                            (su-review--thread-string
                             comment (format "%s:%d" (plist-get comment :file)
                                             (plist-get comment :line))))
                          outdated ""))
       (mapcar (lambda (comment) (plist-get comment :id)) outdated)))))

(defun su-review--on-file-event (buffer event)
  "Redraw BUFFER's comments soon when EVENT touches its comments file.
Editors and `sed -i' write a temporary file and rename it over the
original, so the comments file can be the rename's target, the fourth
element of EVENT, as well as the file the event is about.

One write is several events, so the redraw waits for a burst to end.
A buffer that is not on screen redraws when it is shown again."
  (when (and (buffer-live-p buffer)
             (member (file-name-nondirectory (buffer-local-value 'su-review--file buffer))
                     (mapcar #'file-name-nondirectory
                             (seq-filter #'stringp (list (nth 2 event) (nth 3 event))))))
    (with-current-buffer buffer
      (cond ((timerp su-review--pending))
            ((get-buffer-window buffer t)
             (setq su-review--pending
                   (run-with-timer 0.2 nil #'su-review--render-pending buffer)))
            (t (setq su-review--pending t))))))

(defun su-review--render-pending (buffer)
  "Redraw BUFFER's comments for the change that is pending, if it is live."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq su-review--pending nil)
      (su-review--render))))

(defun su-review--on-shown (window)
  "Redraw the comments of WINDOW's buffer if a change came while it was hidden."
  (let ((buffer (window-buffer window)))
    (when (eq (buffer-local-value 'su-review--pending buffer) t)
      (su-review--render-pending buffer))))

;;; Commands

(defun su-review--comment-id-at-point ()
  "The ID of the comment shown under the line at point.
Asks which when there are several: comments on the same line, or the
outdated block, which is shown under the first line."
  (let ((ids (seq-mapcat (lambda (o) (overlay-get o 'su-review-ids))
                         (seq-filter (lambda (o) (memq o su-review--overlays))
                                     (let ((at (min (point-max) (1+ (line-end-position)))))
                                       (overlays-in at at))))))
    (pcase ids
      ('nil (user-error "No comment under this line"))
      (`(,id) id)
      (_ (completing-read "Comment #: " ids nil t)))))

(defvar-local su-review--compose-done nil
  "Function the compose buffer calls with its text on C-c C-c.")

(defvar-keymap su-review-compose-mode-map
  "C-c C-c" #'su-review-compose-finish
  "C-c C-k" #'su-review-compose-cancel)

(define-minor-mode su-review-compose-mode
  "Writing a review comment or reply."
  :lighter " Compose")

(defun su-review--compose (title done)
  "Pop up a buffer titled TITLE to write text in; call DONE with it."
  (let ((buffer (generate-new-buffer "*review comment*")))
    (pop-to-buffer buffer)
    (text-mode)
    (su-review-compose-mode 1)
    (setq su-review--compose-done done)
    (setq header-line-format
          (format "%s   C-c C-c save, C-c C-k cancel" title))))

(defun su-review-compose-finish ()
  "Save the comment being written."
  (interactive)
  (let ((text (string-trim (buffer-string)))
        (done su-review--compose-done))
    (when (string-empty-p text)
      (user-error "Nothing written; C-c C-k cancels"))
    (quit-window t)
    (funcall done text)))

(defun su-review-compose-cancel ()
  "Throw away the comment being written."
  (interactive)
  (quit-window t))

(defun su-review-comment ()
  "Write a comment on the diff line at point."
  (interactive)
  (let ((line (su-review--line-at-point))
        (buffer (current-buffer)))
    (su-review--compose
     (format "Comment on %s:%d" (nth 0 line) (nth 2 line))
     (lambda (text)
       (with-current-buffer buffer
         (su-review--add su-review--file line text))))))

(defun su-review-reply ()
  "Reply to the comment under the line at point, which opens it again."
  (interactive)
  (let ((id (su-review--comment-id-at-point))
        (buffer (current-buffer)))
    (su-review--compose
     (format "Reply to #%s" id)
     (lambda (text)
       (with-current-buffer buffer
         (su-review--edit su-review--file id
                          (lambda ()
                            (org-todo "OPEN")
                            (org-end-of-subtree t t)
                            (unless (bolp) (insert "\n"))
                            (insert (format "** %s\n%s\n" (user-login-name)
                                            (su-review--indent text))))))))))

(defun su-review-resolve ()
  "Resolve the comment under the line at point, which hides it."
  (interactive)
  (su-review--edit su-review--file (su-review--comment-id-at-point)
                   (lambda () (org-todo "RESOLVED"))))

(defun su-review-open-file ()
  "Visit this review's comments file."
  (interactive)
  (find-file-other-window su-review--file))

(defun su-review-submit ()
  "Ask the Claude working in this worktree to address the open comments.
When the work was done by a subagent, the review goes to the
orchestrator that launched it, which has the pane.  A review opened
from a dashboard row offers that row's agent first, which covers
subagents the status hook never saw."
  (interactive)
  (unless (seq-some (lambda (c) (equal (plist-get c :state) "OPEN"))
                    (su-review--read su-review--file))
    (user-error "No open comments"))
  (let* ((rows (append (and su-review--recipient
                            (su-agents-live-p su-review--recipient)
                            (list su-review--recipient))
                       (su-agents-agents-in su-review--root)))
         (choices (seq-uniq
                   (mapcar (lambda (row) (cons (su-agents-describe row) (plist-get row :target)))
                           (or rows
                               (user-error "No Claude or subagent is working in %s"
                                           su-review--root)))
                   (lambda (a b) (equal (cdr a) (cdr b)))))
         (choice (if (cdr choices)
                     (assoc (completing-read "Send review to: " choices nil t) choices)
                   (car choices))))
    (su-agents-send-to (cdr choice) (format "/address-review %s %s" su-review--file su-review--root))
    (message "Review sent to %s" (car choice))))

(defconst su-review--hooks
  '((magit-refresh-buffer-hook . su-review--render)
    (window-buffer-change-functions . su-review--on-shown)
    ;; Reopening a review makes Magit run the major mode again, which
    ;; drops this mode's buffer-local state but not its overlays and
    ;; file watch; turning the mode off first removes those
    (change-major-mode-hook . su-review--stop)
    (kill-buffer-hook . su-review--stop))
  "Buffer-local hooks `su-review-mode' adds, and the functions it adds.")

;; Magit's hunk and file keymaps are text properties on the diff, which
;; beat a minor mode's keys; of these they only bind C, so comment is c
(defvar-keymap su-review-mode-map
  "c" #'su-review-comment
  "A" #'su-review-reply
  "R" #'su-review-resolve
  "S" #'su-review-submit
  "O" #'su-review-open-file)

(define-minor-mode su-review-mode
  "Review comments on a Magit diff.
\\{su-review-mode-map}"
  :lighter " Review"
  (when su-review--watch
    (file-notify-rm-watch su-review--watch)
    (setq su-review--watch nil))
  (when (timerp su-review--pending)
    (cancel-timer su-review--pending))
  (setq su-review--pending nil)
  (mapc #'delete-overlay su-review--overlays)
  (setq su-review--overlays nil)
  (dolist (hook '(magit-refresh-buffer-hook window-buffer-change-functions
                  change-major-mode-hook kill-buffer-hook))
    (remove-hook hook (alist-get hook su-review--hooks) t))
  (when su-review-mode
    (make-directory (file-name-directory su-review--file) t)
    (setq su-review--watch
          (file-notify-add-watch (file-name-directory su-review--file) '(change)
                                 (apply-partially #'su-review--on-file-event
                                                  (current-buffer))))
    (dolist (hook su-review--hooks)
      (add-hook (car hook) (cdr hook) nil t))
    (su-review--render)))

(defun su-review--stop (&rest _)
  "Turn the review mode off, which removes its overlays and file watch."
  (when su-review-mode
    (su-review-mode -1)))

;;;###autoload
(defun su-review (&optional directory recipient)
  "Review the worktree containing DIRECTORY, or `default-directory'.
Diffs the working tree against its merge-base with origin's default
branch.  Untracked files are not in the diff until they are added.
RECIPIENT is the dashboard row the review was opened from, which
`su-review-submit' offers first."
  (interactive)
  (let* ((default-directory (or (magit-toplevel directory)
                                (user-error "Not in a git repository")))
         (upstream (or (magit-git-string "symbolic-ref" "--short" "refs/remotes/origin/HEAD")
                       (user-error "No origin/HEAD here; run: git remote set-head origin --auto")))
         (base (or (magit-git-string "merge-base" "HEAD" upstream)
                   (user-error "HEAD has no merge-base with %s" upstream)))
         (root default-directory)
         (file (su-review--comment-file))
         ;; A buffer locked to this diff, which Magit's other diffs of the
         ;; repository do not reuse; the arguments are those of
         ;; `magit-diff-working-tree'
         (buffer (magit-setup-buffer #'magit-diff-mode t
                   (magit-buffer-diff-range base)
                   (magit-buffer-diff-typearg nil)
                   (magit-buffer-diff-type 'committed)
                   (magit-buffer-diff-args nil)
                   (magit-buffer-diff-files nil)
                   (magit-buffer-diff-files-suspended nil))))
    (with-current-buffer buffer
      (setq su-review--root (su-agents--root root)
            su-review--base base
            su-review--file file
            su-review--recipient recipient)
      (su-review-mode 1))
    buffer))

(provide 'su-review)
;;; su-review.el ends here
