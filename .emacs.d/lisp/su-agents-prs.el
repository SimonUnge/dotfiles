;;; su-agents-prs.el --- The pull requests that need you -*- lexical-binding: t -*-
;;; Commentary:
;; A buffer, `su-agents-prs' (C-c p), in two groups, each pull request
;; with one reason.  To review, the pull requests of others that need you:
;;
;;   review     a review was asked of you personally; overdue after one
;;              working day
;;   mentioned  it mentions you
;;
;; Yours, every open one, drafts too, so their number stays in sight:
;; merge, changes, ci failed, conflicts, draft, stale (no activity for
;; `su-agents-prs-stale-days' days: close it or push it on) or waiting;
;; see `su-agents-prs--mine-reason'.
;;
;; Team-wide review requests are left out.  GitHub cannot tell a mention
;; you handled from one you did not, so m on a row hides it until it
;; changes on GitHub again.  RET copies its link: Emacs runs in a
;; terminal on the dev box, far from the browser.
;;
;; One GraphQL query through `gh' runs in the background every
;; `su-agents-prs-interval' seconds and on g, so the buffer never waits
;; for GitHub.
;;
;;; Code:

(require 'seq)
(require 'subr-x)
(require 'tabulated-list)

(defgroup su-agents-prs nil
  "The pull requests that need you."
  :group 'tools)

(defcustom su-agents-prs-org "eero-inc"
  "The GitHub organization whose pull requests are shown."
  :type 'string)

(defcustom su-agents-prs-interval 300
  "Seconds between fetches of the pull requests."
  :type 'number)

(defcustom su-agents-prs-stale-days 30
  "Days without activity after which a pull request of yours is stale."
  :type 'number)

(defvar su-agents-prs--rows nil
  "The pull requests that need you, as plists, from the last fetch.")

(defvar su-agents-prs--error nil
  "Why the last fetch failed, or nil.")

(defvar su-agents-prs--hidden (make-hash-table :test 'equal)
  "Pull requests hidden with m: url to its updatedAt when hidden.")

(defvar su-agents-prs--process nil
  "The fetch while one runs.")

(defvar su-agents-prs--timer nil
  "The timer that fetches again.")

(defconst su-agents-prs--fields
  "number title url updatedAt createdAt isDraft mergeable reviewDecision
   author { login } repository { name }"
  "The fields read for every pull request.")

(defconst su-agents-prs--searches-fields
  '(("mine" 100 "commits(last: 1) { nodes { commit { statusCheckRollup { state } } } }
                 latestReviews(first: 20) { nodes { state } }")
    ("review" 50 "timelineItems(itemTypes: [REVIEW_REQUESTED_EVENT], last: 20) {
                    nodes { ... on ReviewRequestedEvent { createdAt requestedReviewer { ... on User { login } } } } }")
    ("mentioned" 50 ""))
  "Each search: its name, how many it reads, and the fields it reads besides
`su-agents-prs--fields'.  All of yours are read, up to 100.")

(defun su-agents-prs--query ()
  "One query with every search, and who you are."
  (format "query(%s) { viewer { login } %s }"
          (mapconcat (lambda (search) (format "$%s: String!" (car search))) su-agents-prs--searches-fields ", ")
          (mapconcat (pcase-lambda (`(,name ,first ,fields))
                       (format "%s: search(query: $%s, type: ISSUE, first: %d) { nodes { ... on PullRequest { %s %s } } }"
                               name name first su-agents-prs--fields fields))
                     su-agents-prs--searches-fields " ")))

(defun su-agents-prs--searches ()
  "The GitHub search query for each search, as (NAME . QUERY)."
  (let ((base (format "is:pr is:open archived:false org:%s" su-agents-prs-org)))
    `(("mine" . ,(concat base " author:@me"))
      ("review" . ,(concat base " user-review-requested:@me"))
      ("mentioned" . ,(concat base " mentions:@me -author:@me")))))

(defun su-agents-prs--weekday-seconds (from to)
  "Seconds between epoch times FROM and TO that fall on Monday to Friday."
  (let ((total 0) (time from))
    (while (< time to)
      (let* ((decoded (decode-time time))
             (day-end (float-time (encode-time (list 0 0 0 (1+ (decoded-time-day decoded))
                                                     (decoded-time-month decoded)
                                                     (decoded-time-year decoded) nil -1 nil))))
             (end (min day-end to)))
        (unless (memq (decoded-time-weekday decoded) '(0 6))
          (setq total (+ total (- end time))))
        (setq time end)))
    total))

(defun su-agents-prs--time (string)
  "The epoch seconds of ISO 8601 STRING."
  (float-time (date-to-time string)))

(defun su-agents-prs--requested-at (pr me)
  "When review of PR was last asked of ME, or nil."
  (car (last (seq-keep (lambda (event)
                         (and (equal (plist-get (plist-get event :requestedReviewer) :login) me)
                              (su-agents-prs--time (plist-get event :createdAt))))
                       (plist-get (plist-get pr :timelineItems) :nodes)))))

(defun su-agents-prs--mine-reason (pr)
  "The state of PR, one of yours, as one reason.
The first that holds of: merge (approved, mergeable, checks passed or
none), changes (changes requested), ci failed, conflicts, draft, stale
\(no activity for `su-agents-prs-stale-days' days), waiting.  Approved is
read from the latest reviews: reviewDecision is empty in repos that
require no review."
  (let* ((checks (plist-get (plist-get (plist-get (car (plist-get (plist-get pr :commits) :nodes)) :commit)
                                       :statusCheckRollup)
                            :state))
         (reviews (mapcar (lambda (review) (plist-get review :state))
                          (plist-get (plist-get pr :latestReviews) :nodes)))
         (changes (or (equal (plist-get pr :reviewDecision) "CHANGES_REQUESTED")
                      (member "CHANGES_REQUESTED" reviews)))
         (idle (- (float-time) (su-agents-prs--time (plist-get pr :updatedAt)))))
    (cond ((plist-get pr :isDraft)
           (if (> idle (* su-agents-prs-stale-days 86400)) "stale" "draft"))
          (changes "changes")
          ((member checks '("FAILURE" "ERROR")) "ci failed")
          ((equal (plist-get pr :mergeable) "CONFLICTING") "conflicts")
          ((and (member "APPROVED" reviews)
                (equal (plist-get pr :mergeable) "MERGEABLE")
                (member checks '(nil "SUCCESS")))
           "merge")
          ((> idle (* su-agents-prs-stale-days 86400)) "stale")
          (t "waiting"))))

(defun su-agents-prs--reason (name pr me)
  "PR's reason to be shown, from search NAME, as (REASON . SINCE).
SINCE is when it started to need you, or for yours when it last
changed, in epoch seconds."
  (pcase name
    ("mine" (cons (su-agents-prs--mine-reason pr) (su-agents-prs--time (plist-get pr :updatedAt))))
    ("review"
     (let ((since (or (su-agents-prs--requested-at pr me)
                      (su-agents-prs--time (plist-get pr :createdAt)))))
       (cons (if (> (su-agents-prs--weekday-seconds since (float-time)) 86400) "overdue" "review")
             since)))
    ("mentioned" (cons "mentioned" (su-agents-prs--time (plist-get pr :updatedAt))))))

(defun su-agents-prs--rows-from (data)
  "The rows from the query's DATA: one per pull request, its first reason."
  (let ((me (plist-get (plist-get data :viewer) :login))
        rows)
    (dolist (name (mapcar #'car su-agents-prs--searches-fields))
      (dolist (pr (plist-get (plist-get data (intern (concat ":" name))) :nodes))
        (unless (seq-find (lambda (row) (equal (plist-get row :url) (plist-get pr :url))) rows)
          (when-let* ((reason (su-agents-prs--reason name pr me)))
            (push (list :url (plist-get pr :url)
                        :mine (equal name "mine")
                        :reason (car reason)
                        :since (cdr reason)
                        :number (plist-get pr :number)
                        :title (plist-get pr :title)
                        :repo (plist-get (plist-get pr :repository) :name)
                        :author (plist-get (plist-get pr :author) :login)
                        :updated (plist-get pr :updatedAt))
                  rows)))))
    (nreverse rows)))

(defconst su-agents-prs-buffer-name "*pull requests*")

(defun su-agents-prs--redraw ()
  "Redraw the pull requests buffer, if it exists."
  (when-let* ((buffer (get-buffer su-agents-prs-buffer-name)))
    (with-current-buffer buffer
      (su-agents-prs--print))))

(defun su-agents-prs-refresh ()
  "Fetch the pull requests that need you, in the background."
  (interactive)
  (unless (process-live-p su-agents-prs--process)
    (let ((buffer (generate-new-buffer " *su-agents-prs*")))
      (setq su-agents-prs--process
            (make-process
             :name "su-agents-prs"
             :buffer buffer
             :noquery t
             :connection-type 'pipe
             :stderr (get-buffer-create " *su-agents-prs-stderr*")
             :command (append (list "gh" "api" "graphql" "-f" (concat "query=" (su-agents-prs--query)))
                              (mapcan (pcase-lambda (`(,name . ,search))
                                        (list "-f" (format "%s=%s" name search)))
                                      (su-agents-prs--searches)))
             :sentinel
             (lambda (process _event)
               (unless (process-live-p process)
                 (unwind-protect
                     (if (zerop (process-exit-status process))
                         (progn
                           (setq su-agents-prs--rows
                                 (su-agents-prs--rows-from
                                  (plist-get (with-current-buffer buffer
                                               (json-parse-string (buffer-string) :object-type 'plist
                                                                  :array-type 'list :null-object nil
                                                                  :false-object nil))
                                             :data))
                                 su-agents-prs--error nil)
                           (su-agents-prs--forget-closed))
                       (setq su-agents-prs--error
                             (string-trim (with-current-buffer " *su-agents-prs-stderr*" (buffer-string)))))
                   (kill-buffer buffer)
                   (with-current-buffer " *su-agents-prs-stderr*" (erase-buffer))
                   (su-agents-prs--redraw)))))))))

(defun su-agents-prs--hidden-p (row)
  "Non-nil if ROW was hidden with m and has not changed since."
  (equal (gethash (plist-get row :url) su-agents-prs--hidden) (plist-get row :updated)))

(defcustom su-agents-prs-dismissed-file
  (expand-file-name "su-agents/prs-dismissed.json" (or (getenv "XDG_STATE_HOME") "~/.local/state"))
  "File the pull requests dismissed with d are kept in."
  :type 'file)

(defvar su-agents-prs--dismissed 'unread
  "The urls of the pull requests dismissed with d, or `unread' before the file is.")

(defun su-agents-prs--dismissed ()
  "The dismissed urls, read from their file the first time."
  (when (eq su-agents-prs--dismissed 'unread)
    (setq su-agents-prs--dismissed
          (and (file-exists-p su-agents-prs-dismissed-file)
               (with-temp-buffer
                 (insert-file-contents su-agents-prs-dismissed-file)
                 (json-parse-buffer :array-type 'list)))))
  su-agents-prs--dismissed)

(defun su-agents-prs--set-dismissed (urls)
  "Store URLS as the dismissed pull requests, in memory and in their file."
  (setq su-agents-prs--dismissed urls)
  (make-directory (file-name-directory su-agents-prs-dismissed-file) t)
  (with-temp-file su-agents-prs-dismissed-file
    (insert (json-serialize (vconcat urls)))))

(defun su-agents-prs--forget-closed ()
  "Drop from the dismissed those no fetch finds any more: closed or merged.
One asked of you again after it left your list comes back."
  (let ((open (seq-filter (lambda (url) (seq-find (lambda (row) (equal (plist-get row :url) url))
                                                  su-agents-prs--rows))
                          (su-agents-prs--dismissed))))
    (unless (equal open (su-agents-prs--dismissed))
      (su-agents-prs--set-dismissed open))))

(defun su-agents-prs--dismissed-p (row)
  "Non-nil if ROW was dismissed with d."
  (member (plist-get row :url) (su-agents-prs--dismissed)))

(defun su-agents-prs--age (since)
  "How long ago SINCE was, as 3h or 2d."
  (let ((seconds (- (float-time) since)))
    (if (< seconds 86400)
        (format "%dh" (/ seconds 3600))
      (format "%dd" (/ seconds 86400)))))

(defconst su-agents-prs--order
  '("overdue" "review" "mentioned"
    "merge" "changes" "ci failed" "conflicts" "stale" "waiting" "draft")
  "The reasons, most urgent first: those of others, then yours.")

(defun su-agents-prs--face (reason)
  "The face REASON is shown in."
  (pcase reason
    ((or "overdue" "review" "changes" "ci failed") 'error)
    ("merge" 'success)
    ((or "mentioned" "conflicts" "stale") 'warning)
    ("waiting" 'default)
    (_ 'shadow)))

(defvar su-agents-prs--show-hidden nil
  "Non-nil to list the pull requests hidden with m and dismissed with d too.")

(defun su-agents-prs--put-away-p (row)
  "Non-nil if ROW was hidden with m or dismissed with d."
  (or (su-agents-prs--hidden-p row) (su-agents-prs--dismissed-p row)))

(defun su-agents-prs--shown ()
  "The pull requests to list: not hidden with m nor dismissed with d,
unless D shows those too.  Most urgent first, the oldest first within
a reason."
  (sort (if su-agents-prs--show-hidden
            (copy-sequence su-agents-prs--rows)
          (seq-remove #'su-agents-prs--put-away-p su-agents-prs--rows))
        (lambda (a b)
          (let ((ra (seq-position su-agents-prs--order (plist-get a :reason)))
                (rb (seq-position su-agents-prs--order (plist-get b :reason))))
            (if (= ra rb)
                (< (plist-get a :since) (plist-get b :since))
              (< ra rb))))))

;;; The pull requests buffer

(defun su-agents-prs--entry (row)
  "ROW as an entry of the pull requests buffer.
One hidden or dismissed, listed with D, says so and is dimmed."
  (let* ((reason (plist-get row :reason))
         (away (cond ((su-agents-prs--dismissed-p row) "dismissed")
                     ((su-agents-prs--hidden-p row) "hidden")))
         (dim (lambda (text) (if away (propertize text 'face 'shadow) text))))
    (list (plist-get row :url)
          (vector (if away
                      (propertize away 'face 'shadow)
                    (propertize reason 'face (su-agents-prs--face reason)))
                  (funcall dim (plist-get row :repo))
                  (funcall dim (format "#%s" (plist-get row :number)))
                  ;; `tabulated-list-print' truncates a cell only at the window edge
                  (funcall dim (truncate-string-to-width (plist-get row :title) 70 nil nil "…"))
                  (funcall dim (if (plist-get row :mine)
                                   ""
                                 (truncate-string-to-width (concat "@" (plist-get row :author)) 20 nil nil "…")))
                  (funcall dim (su-agents-prs--age (plist-get row :since)))))))

(defun su-agents-prs--print ()
  "Fill the pull requests buffer from the last fetch: yours, then to review."
  (let ((shown (su-agents-prs--shown))
        (hidden (seq-count (lambda (row) (and (su-agents-prs--hidden-p row) (not (su-agents-prs--dismissed-p row))))
                           su-agents-prs--rows))
        (dismissed (seq-count #'su-agents-prs--dismissed-p su-agents-prs--rows)))
    ;; To review first: it is short and urgent, yours are many
    (setq tabulated-list-groups
          (seq-keep (pcase-lambda (`(,heading . ,mine))
                      (when-let* ((rows (seq-filter (lambda (row) (eq (plist-get row :mine) mine)) shown)))
                        ;; The count is of those not put away, D or not
                        (cons (concat (propertize heading 'face 'bold)
                                      (format " (%d)" (seq-count (lambda (row) (not (su-agents-prs--put-away-p row)))
                                                                 rows)))
                              (mapcar #'su-agents-prs--entry rows))))
                    '(("To review" . nil) ("Yours" . t))))
    (setq mode-line-process
          (cond (su-agents-prs--error (propertize (format " gh failed: %s" su-agents-prs--error) 'face 'error))
                ((> (+ hidden dismissed) 0)
                 (concat " "
                         (string-join (delq nil (list (and (> hidden 0) (format "%d hidden" hidden))
                                                      (and (> dismissed 0) (format "%d dismissed" dismissed))))
                                      ", ")
                         (if su-agents-prs--show-hidden ", listed (D)" ", D lists them")))))
    (tabulated-list-print t)))

(defun su-agents-prs-copy ()
  "Copy the link of the pull request at point."
  (interactive)
  (let ((url (or (tabulated-list-get-id) (user-error "No pull request on this line"))))
    (kill-new url)
    (message "Copied %s" url)))

(defun su-agents-prs-hide ()
  "Hide the pull request at point until it changes on GitHub.
On one hidden already, listed with D, show it again."
  (interactive)
  (let* ((url (or (tabulated-list-get-id) (user-error "No pull request on this line")))
         (row (seq-find (lambda (row) (equal (plist-get row :url) url)) su-agents-prs--rows)))
    (if (su-agents-prs--hidden-p row)
        (remhash url su-agents-prs--hidden)
      (puthash url (plist-get row :updated) su-agents-prs--hidden))
    (su-agents-prs--redraw)))

(defun su-agents-prs-dismiss ()
  "Dismiss the pull request at point for good: done, or not yours to care about.
Unlike m it stays hidden when the pull request changes, and across
restarts, until it is closed or merged.  On one dismissed already,
listed with D, bring it back."
  (interactive)
  (let ((url (or (tabulated-list-get-id) (user-error "No pull request on this line"))))
    (su-agents-prs--set-dismissed (if (member url (su-agents-prs--dismissed))
                                      (remove url (su-agents-prs--dismissed))
                                    (cons url (su-agents-prs--dismissed))))
    (su-agents-prs--redraw)))

(defcustom su-agents-prs-clones-dir (expand-file-name "~/git")
  "Directory with a clone of each repository, named after it."
  :type 'directory)

(defconst su-agents-prs--review-levels '("low" "medium" "high" "xhigh" "max")
  "The levels C-u c offers.  /code-review keeps max for when you ask for
it yourself, as picking it here is; it is the costliest level and starts
many reviewer subagents.")

(defun su-agents-prs--clone (repo)
  "Your clone of REPO in `su-agents-prs-org', or an error if there is none."
  (let ((dir (expand-file-name repo su-agents-prs-clones-dir)))
    (unless (and (file-directory-p (expand-file-name ".git" dir))
                 (string-match-p (format "[:/]%s/%s\\(?:\\.git\\)?\\'"
                                         (regexp-quote su-agents-prs-org) (regexp-quote repo))
                                 (string-trim (shell-command-to-string
                                               (format "git -C %s remote get-url origin"
                                                       (shell-quote-argument dir))))))
      (user-error "No clone of %s/%s in %s" su-agents-prs-org repo dir))
    dir))

(defun su-agents-prs--tmux (&rest args)
  "Run tmux with ARGS and return its trimmed output, or signal its error."
  (with-temp-buffer
    (unless (zerop (apply #'call-process "tmux" nil t nil args))
      (error "tmux %s: %s" (car args) (string-trim (buffer-string))))
    (string-trim (buffer-string))))

(defcustom su-agents-prs-reviews-dir (expand-file-name "~/git/reviews")
  "Directory the review worktrees are made in, one per pull request."
  :type 'directory)

(defun su-agents-prs--review-command (clone worktree number level url)
  "The shell command a review window runs.
It fetches pull request NUMBER's head into CLONE as refs/su-reviews/NUMBER,
which no branch uses, then checks it out detached in WORKTREE, made the
first time and moved to the new head after, and runs Claude there with
/code-review on its URL, at LEVEL if non-nil.  In its own worktree the review
cannot switch the branch of an agent working in CLONE."
  (let ((ref (concat "refs/su-reviews/" number))
        (q #'shell-quote-argument))
    (format "cd %s && git fetch origin %s && { if [ -d %s ]; then git -C %s checkout --detach %s; else git worktree add --detach %s %s; fi; } && cd %s && claude %s"
            (funcall q clone)
            (funcall q (format "+refs/pull/%s/head:%s" number ref))
            (funcall q worktree) (funcall q worktree) (funcall q ref)
            (funcall q worktree) (funcall q ref)
            (funcall q worktree)
            (funcall q (string-join (delq nil (list "/code-review" level url)) " ")))))

(defun su-agents-prs-code-review (level)
  "Start a new Claude session running /code-review on the pull request at point.
It runs in a new tmux window in the tmux session this frame shows, so
the agent dashboard lists it, in a worktree of its own at the pull
request's head: see `su-agents-prs--review-command'.  The window does
the fetch and checkout, so Emacs does not wait for them.  With a prefix
argument, ask for the review LEVEL first; without, /code-review uses the
level you used last.  Nothing is posted to GitHub."
  (interactive (list (and current-prefix-arg
                          (completing-read "Review level: " su-agents-prs--review-levels nil t))))
  (let* ((url (or (tabulated-list-get-id) (user-error "No pull request on this line")))
         (row (seq-find (lambda (row) (equal (plist-get row :url) url)) su-agents-prs--rows))
         (clone (su-agents-prs--clone (plist-get row :repo)))
         (number (number-to-string (plist-get row :number)))
         (worktree (expand-file-name (format "%s-%s" (plist-get row :repo) number) su-agents-prs-reviews-dir))
         (tty (terminal-name (frame-terminal)))
         (session (and tty (string-prefix-p "/dev/" tty)
                       (ignore-errors (su-agents-prs--tmux "display-message" "-p" "-c" tty "#{session_name}"))))
         (pane (apply #'su-agents-prs--tmux
                      (append (list "new-window" "-d" "-P" "-F" "#{pane_id}")
                              (and session (list "-t" (concat "=" session ":")))
                              (list "-n" (concat "review-" number) "-c" clone)))))
    (make-directory su-agents-prs-reviews-dir t)
    ;; Typed into the window's shell, so the window stays when Claude exits
    (su-agents-prs--tmux "send-keys" "-t" pane "-l" (su-agents-prs--review-command clone worktree number level url))
    (su-agents-prs--tmux "send-keys" "-t" pane "Enter")
    (message "Reviewing %s#%s in tmux window review-%s, worktree %s; C-c a lists it"
             (plist-get row :repo) number number (abbreviate-file-name worktree))))

(defun su-agents-prs-toggle-hidden ()
  "List the hidden and dismissed pull requests too, dimmed, or stop listing them.
On one of them, m or d brings it back."
  (interactive)
  (setq su-agents-prs--show-hidden (not su-agents-prs--show-hidden))
  (su-agents-prs--redraw)
  (message (if su-agents-prs--show-hidden
               "Listing hidden and dismissed too; m or d on one brings it back"
             "Hidden and dismissed left out")))

(defun su-agents-prs-unhide-all ()
  "Show every pull request hidden with m or dismissed with d again."
  (interactive)
  (clrhash su-agents-prs--hidden)
  (when (su-agents-prs--dismissed)
    (su-agents-prs--set-dismissed nil))
  (su-agents-prs--redraw))

(defvar-keymap su-agents-prs-mode-map
  :parent tabulated-list-mode-map
  "RET" #'su-agents-prs-copy
  "m"   #'su-agents-prs-hide
  "d"   #'su-agents-prs-dismiss
  "D"   #'su-agents-prs-toggle-hidden
  "c"   #'su-agents-prs-code-review
  "U"   #'su-agents-prs-unhide-all
  "g"   #'su-agents-prs-refresh)

(define-derived-mode su-agents-prs-mode tabulated-list-mode "PRs"
  "The pull requests that need you: see `su-agents-prs--reason'.
RET copies the link, m hides one until it changes on GitHub, d
dismisses one for good (until it is closed or merged), D lists the
hidden and dismissed too, dimmed, where m or d on one brings it back,
U brings them all back, c starts a Claude /code-review of one in a
new tmux window (C-u c asks for the level), g fetches now.
\\{su-agents-prs-mode-map}"
  (setq tabulated-list-format [("Why" 9 nil)
                               ("Repo" 24 nil)
                               ("PR" 7 nil)
                               ("Title" 70 nil)
                               ("Who" 20 nil)
                               ("Age" 0 nil)])
  (setq tabulated-list-padding 1)
  (tabulated-list-init-header))

;;;###autoload
(defun su-agents-prs ()
  "Show the pull requests that need you."
  (interactive)
  (with-current-buffer (get-buffer-create su-agents-prs-buffer-name)
    (unless (derived-mode-p 'su-agents-prs-mode)
      (su-agents-prs-mode))
    (su-agents-prs--print)
    (pop-to-buffer-same-window (current-buffer))))

(when (timerp su-agents-prs--timer)
  (cancel-timer su-agents-prs--timer))
(setq su-agents-prs--timer (run-with-timer 0 su-agents-prs-interval #'su-agents-prs-refresh))

(provide 'su-agents-prs)
;;; su-agents-prs.el ends here
