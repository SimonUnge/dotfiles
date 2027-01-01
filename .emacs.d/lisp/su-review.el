;;; su-review.el --- Local review comments on a worktree's diff -*- lexical-binding: t -*-
;;; Commentary:
;; GitHub-style review of an agent's work without leaving Emacs.
;; `su-review' opens a Magit diff of the working tree against the
;; merge-base with origin's default branch, so it shows committed and
;; uncommitted changes together.  On a diff line, c writes a comment,
;; which is shown under that line.  S submits the review: it sends
;; `/address-review <comments file> <worktree>' to the Claude that owns
;; the work, which answers each comment in the same file.  Its replies
;; show up as they are written.  In the review of a pull request, made
;; with r or c in `su-agents-prs', P posts the open comments to it as one
;; GitHub review, and S has a Claude answer the questions in them, one
;; started for it if none runs there.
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

;; Loaded by S only in the review of a pull request
(declare-function su-agents-prs-ask "su-agents-prs" (worktree file url number))
(declare-function su-agents-prs-ask-prompt "su-agents-prs" (file worktree url))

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

(defun su-review--body-text ()
  "The comment under the heading at point, without its replies or indent."
  (save-excursion
    (org-end-of-meta-data t)
    (let ((start (point)))
      (outline-next-heading)
      (string-trim (replace-regexp-in-string
                    "^  " "" (buffer-substring-no-properties start (point)))))))

(defun su-review--read (file)
  "Every comment in FILE as a plist.
START_LINE, the first line of a range, and FINDING, the finding of a
headless pull request review it came from, are only on some."
  (su-review--with-file file
    (org-map-entries
     (lambda ()
       (list :id (org-entry-get nil "ID")
             :state (org-get-todo-state)
             :file (org-entry-get nil "PATH")
             :side (org-entry-get nil "SIDE")
             :line (string-to-number (org-entry-get nil "LINE"))
             :start-line (when-let* ((start (org-entry-get nil "START_LINE")))
                           (string-to-number start))
             :finding (org-entry-get nil "FINDING")
             :line-text (org-entry-get nil "LINE_TEXT")
             :thread (su-review--thread-text)
             :body (su-review--body-text)))
     "LEVEL=1")))

(defun su-review--indent (text)
  "TEXT with every line indented, so no line can start an Org heading."
  (replace-regexp-in-string "^" "  " (string-trim text)))

(defun su-review--append-reply (author text)
  "Append a reply by AUTHOR with TEXT to the comment at point."
  (org-end-of-subtree t t)
  (unless (bolp) (insert "\n"))
  (insert (format "** %s\n%s\n" author (su-review--indent text))))

(defun su-review--edit (file id function)
  "Call FUNCTION at the heading of comment ID in FILE, then save FILE."
  (su-review--with-file file
    (goto-char (or (org-find-property "ID" id)
                   (error "No comment %s in %s" id file)))
    (funcall function)
    (write-region nil nil file nil 'silent)))

(defun su-review--add (file comment text &optional properties)
  "Append COMMENT (file, side, line, line text) with TEXT to FILE.
PROPERTIES, an alist of names and values, are added to the usual ones."
  (make-directory (file-name-directory file) t)
  (su-review--with-file file
    (when (= (point-min) (point-max))
      (insert "#+TODO: OPEN ADDRESSED | RESOLVED\n"))
    (let ((id (1+ (apply #'max 0 (mapcar #'string-to-number
                                         (org-property-values "ID"))))))
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (pcase-let ((`(,path ,side ,line ,line-text) comment))
        (insert (format "* OPEN %s:%d\n:PROPERTIES:\n:ID: %d\n:PATH: %s\n:SIDE: %s\n:LINE: %d\n:SHA: %s\n:LINE_TEXT: %s\n%s:END:\n%s\n"
                        path line id path side line (magit-rev-parse "HEAD")
                        (string-trim line-text)
                        (mapconcat (pcase-lambda (`(,name . ,value)) (format ":%s: %s\n" name value))
                                   properties "")
                        (su-review--indent text)))))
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
  "Where COMMENT's line is in the diff LINES: (LINE . POSITION), or nil.
Of the lines with the comment's text in its file, the nearest to the
line number it was written on."
  (let ((line (plist-get comment :line)))
    (seq-reduce (lambda (best candidate)
                  (if (or (null best)
                          (< (abs (- (car candidate) line)) (abs (- (car best) line))))
                      candidate
                    best))
                (gethash (list (plist-get comment :file) (plist-get comment :side)
                               (plist-get comment :line-text))
                         lines)
                nil)))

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

(defconst su-review-general-path "(general)"
  "The PATH of a comment on the change as a whole, which has LINE 0.
A comment on a file but no line of it has the file's PATH and LINE 0.")

(defun su-review--where (comment)
  "Where COMMENT is, as path:line, or the path alone when it is on no line."
  (if (zerop (plist-get comment :line))
      (plist-get comment :file)
    (format "%s:%d" (plist-get comment :file) (plist-get comment :line))))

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
        (if-let* ((pos (cdr (su-review--locate comment lines))))
            (su-review--show-at pos (su-review--thread-string comment)
                                (list (plist-get comment :id)))
          (push comment outdated))))
    (when outdated
      (setq outdated (nreverse outdated))
      (su-review--show-at
       (point-min)
       (concat (propertize "  Not on a line of this diff: the line changed, is not in the diff, or there is none\n"
                           'face 'bold)
               (mapconcat (lambda (comment)
                            (su-review--thread-string comment (su-review--where comment)))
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
                            (su-review--append-reply (user-login-name) text))))))))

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
subagents the status hook never saw.

In the review of a pull request, someone else's, the Claude only
answers what the comments ask: see `su-agents-prs-ask-prompt'.  With
no Claude in the worktree, one is started for it, resuming the
headless review's session if there was one: see `su-agents-prs-ask'."
  (interactive)
  (unless (seq-some (lambda (c) (equal (plist-get c :state) "OPEN"))
                    (su-review--read su-review--file))
    (user-error "No open comments"))
  (let* ((pr (and (file-exists-p (expand-file-name "pr-url" (file-name-directory su-review--file)))
                  (su-review--pull-request)))
         ;; Only panes Claude's registry has a live session in: the tmux
         ;; listing is as old as the dashboard's last refresh, and can still
         ;; show a Claude, like a finished headless review, in what is now a shell
         (rows (seq-filter (lambda (row) (gethash (plist-get row :target) su-agents--sessions))
                           (append (and su-review--recipient
                                        (su-agents-live-p su-review--recipient)
                                        (list su-review--recipient))
                                   (su-agents-agents-in su-review--root)))))
    (when pr
      (require 'su-agents-prs))
    (if (and pr (null rows))
        (su-agents-prs-ask su-review--root su-review--file (nth 3 pr) (nth 2 pr))
      (let* ((choices (seq-uniq
                       (mapcar (lambda (row) (cons (su-agents-describe row) (plist-get row :target)))
                               (or rows
                                   (user-error "No Claude or subagent is working in %s"
                                               su-review--root)))
                       (lambda (a b) (equal (cdr a) (cdr b)))))
             (choice (if (cdr choices)
                         (assoc (completing-read "Send review to: " choices nil t) choices)
                       (car choices))))
        (su-agents-send-to (cdr choice)
                           (if pr
                               (su-agents-prs-ask-prompt su-review--file su-review--root (nth 3 pr))
                             (format "/address-review %s %s" su-review--file su-review--root)))
        (message "Review sent to %s" (car choice))))))

;;; Posting to the pull request

(defconst su-review-post-marker "To post:"
  "A line that starts the part of a comment P posts.
A comment without the line is posted whole.")

(defun su-review--pull-request ()
  "This review's pull request as (OWNER REPO NUMBER URL).
Read from agent-review/pr-url, which only a review started with r or c in
the pull requests buffer has."
  (let ((file (expand-file-name "pr-url" (file-name-directory su-review--file))))
    (unless (file-exists-p file)
      (user-error "Not the review of a pull request: r in C-c p starts one"))
    (let ((url (string-trim (with-temp-buffer
                              (insert-file-contents file)
                              (buffer-string)))))
      (unless (string-match "github\\.com/\\([^/]+\\)/\\([^/]+\\)/pull/\\([0-9]+\\)" url)
        (error "No pull request URL in %s" file))
      (list (match-string 1 url) (match-string 2 url) (match-string 3 url) url))))

(defun su-review--posted-text (comment)
  "The text of COMMENT that is posted: after `su-review-post-marker', or all."
  (let ((body (plist-get comment :body)))
    (if (string-match (concat "^" (regexp-quote su-review-post-marker) "\n") body)
        (string-trim (substring body (match-end 0)))
      body)))

(defun su-review--to-post ()
  "The open comments as (INLINE . ELSEWHERE).
INLINE are those on a line of this diff, each as (COMMENT . LINE), LINE
being where it is now; ELSEWHERE the rest, which go in the review's
overall comment, as GitHub takes review comments only on diff lines."
  (let ((lines (su-review--diff-lines))
        inline elsewhere)
    (dolist (comment (su-review--read su-review--file))
      (when (equal (plist-get comment :state) "OPEN")
        (if-let* ((at (su-review--locate comment lines)))
            (push (cons comment (car at)) inline)
          (push comment elsewhere))))
    (cons (nreverse inline) (nreverse elsewhere))))

(defun su-review--github-comment (comment line)
  "COMMENT, now on LINE, as a comment of a GitHub review.
A range keeps its length when the comment has moved."
  (let* ((side (if (equal (plist-get comment :side) "old") "LEFT" "RIGHT"))
         (start (plist-get comment :start-line))
         (start (and start (+ start (- line (plist-get comment :line))))))
    `(:path ,(plist-get comment :file) :line ,line :side ,side
            :body ,(su-review--posted-text comment)
            ,@(and start (< 0 start line) `(:start_line ,start :start_side ,side)))))

(defun su-review--overall-body (comments)
  "The overall comment of the review, from COMMENTS not on a diff line."
  (mapconcat (lambda (comment)
               (if (equal (plist-get comment :file) su-review-general-path)
                   (su-review--posted-text comment)
                 (format "`%s`\n\n%s" (su-review--where comment) (su-review--posted-text comment))))
             comments "\n\n"))

(defun su-review--show-post (url commit event body comments)
  "Show what posting sends: to URL at COMMIT as EVENT, BODY and COMMENTS."
  (with-current-buffer (get-buffer-create "*review to post*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "Pull request %s\nCommit %s\nAs %s\n\nOverall comment:\n\n%s\n\n%d inline comments:\n"
                      url commit (or event "a pending review, submitted later on GitHub")
                      (if (string-empty-p body) "(none)" body) (length comments)))
      (dolist (comment comments)
        (insert (format "\n----- %s:%s%d (%s)\n%s\n"
                        (plist-get comment :path)
                        (if-let* ((start (plist-get comment :start_line))) (format "%d-" start) "")
                        (plist-get comment :line) (plist-get comment :side)
                        (plist-get comment :body)))))
    (goto-char (point-min))
    (special-mode)
    (display-buffer (current-buffer))))

(defun su-review--gh-post (path json)
  "POST JSON to the GitHub API PATH with gh and return the parsed response.
On failure, a user error with what GitHub and gh said."
  (let ((stderr (make-temp-file "su-review-gh")))
    (unwind-protect
        (with-temp-buffer
          (insert json)
          (unless (zerop (call-process-region (point-min) (point-max) "gh" t (list t stderr) nil
                                              "api" "--method" "POST" path "--input" "-"))
            (user-error "GitHub refused the review: %s %s"
                        (string-trim (buffer-string))
                        (string-trim (with-temp-buffer
                                       (insert-file-contents stderr)
                                       (buffer-string)))))
          (json-parse-string (buffer-string) :object-type 'plist :null-object nil :false-object nil))
      (delete-file stderr))))

(defun su-review-post ()
  "Post the open comments to the pull request as one GitHub review.
Only in the review of a pull request started with r or c in the pull
requests buffer.  Comments on a line of the diff are posted on it, the
rest in the review's overall comment.  Of a comment with a line
\"To post:\", only what follows it is posted.  Asks for the review's
event, shows the exact text, and posts only when you confirm.  Posted
comments are marked ADDRESSED, with a reply that links the review, so
they are not posted again."
  (interactive)
  (pcase-let* ((`(,owner ,repo ,number ,url) (su-review--pull-request))
               (`(,inline . ,elsewhere) (su-review--to-post)))
    (unless (or inline elsewhere)
      (user-error "No open comments to post"))
    (let* ((event (completing-read "Post as: " '("COMMENT" "APPROVE" "REQUEST_CHANGES" "pending") nil t))
           (event (unless (equal event "pending") event))
           (body (su-review--overall-body elsewhere))
           (body (if (string-empty-p body)
                     (string-trim (read-string "Overall comment (empty for none): "))
                   body))
           (comments (mapcar (pcase-lambda (`(,comment . ,line)) (su-review--github-comment comment line))
                             inline))
           (commit (magit-rev-parse "HEAD")))
      (su-review--show-post url commit event body comments)
      (unless (yes-or-no-p (format "Post %d inline comments%s to %s? "
                                   (length comments) (if (string-empty-p body) "" " and the overall one") url))
        (user-error "Nothing posted"))
      (let* ((review (su-review--gh-post
                      (format "repos/%s/%s/pulls/%s/reviews" owner repo number)
                      (json-serialize `(:commit_id ,commit
                                        :comments ,(vconcat comments)
                                        ,@(and event `(:event ,event))
                                        ,@(and (not (string-empty-p body)) `(:body ,body))))))
             (link (plist-get review :html_url)))
        (dolist (comment (append (mapcar #'car inline) elsewhere))
          (su-review--edit su-review--file (plist-get comment :id)
                           (lambda ()
                             (org-todo "ADDRESSED")
                             (su-review--append-reply "posted" link))))
        (su-review--render)
        (message (if event "Posted %s" "Saved as a pending review, submit it on GitHub: %s") link)))))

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
  "P" #'su-review-post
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
