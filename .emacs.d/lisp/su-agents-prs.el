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
;; r opens one in su-review, the Magit diff with local comments, in a
;; review worktree at its head, for you to review.  c has a headless
;; Claude /code-review that may only read review it; its findings become
;; comments on the diff lines of the same review.  P there posts the
;; ones you keep as one GitHub review.  A review worktree goes when its
;; pull request is merged or closed, or on k.
;;
;; One GraphQL query through `gh' runs in the background every
;; `su-agents-prs-interval' seconds and on g, so the buffer never waits
;; for GitHub.
;;
;;; Code:

(require 'seq)
(require 'subr-x)
(require 'tabulated-list)

;; su-review, and Magit with it, loads only when a review is loaded or opened
(declare-function su-review "su-review" (&optional directory recipient))
(declare-function su-review--add "su-review" (file comment text &optional properties))
(declare-function su-review--comment-file "su-review" ())
(declare-function su-review--edit "su-review" (file id function))
(declare-function su-review--read "su-review" (file))
(declare-function org-todo "org" (&optional arg))
(defvar su-review-general-path)
(defvar su-review-post-marker)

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
   headRefOid author { login } repository { name }"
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
                        :updated (plist-get pr :updatedAt)
                        :head (plist-get pr :headRefOid))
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
                           (su-agents-prs--forget-closed)
                           (su-agents-prs--clean-reviews))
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

(defconst su-agents-prs--review-tools
  '("Read" "Grep" "Glob" "Skill" "Agent"
    "Bash(git diff *)" "Bash(git log *)" "Bash(git show *)" "Bash(git status *)"
    "Bash(git blame *)" "Bash(git merge-base *)" "Bash(git rev-parse *)"
    "Bash(git ls-files *)" "Bash(git grep *)"
    "Bash(gh pr view *)" "Bash(gh pr diff *)" "Bash(gh search *)"
    "Bash(grep *)" "Bash(head *)" "Bash(tail *)" "Bash(wc *)" "Bash(sort *)")
  "The tools the headless review may use without asking: read-only ones
and what /code-review needs.  It runs in dontAsk mode, so every other
tool call is denied; none of these can push, post or write a file.
Not `gh api', which can post.")

(defun su-agents-prs--review-prompt (level url)
  "The prompt of the headless review of pull request URL, at LEVEL if non-nil."
  (format "Review the pull request %s with the code-review skill: run it with the arguments `%s`. Do every step it asks for, its subagents included. The person who asked reads the findings and posts the ones they keep themselves, so post nothing anywhere: no comments or reviews on GitHub (do not pass --comment), and change no files (do not pass --fix). This directory is a checkout of the pull request's head.

The skill runs as a fork of you and ends with its findings as its text reply. When it has returned, your own final reply is read by a program: make it one JSON object and nothing else, no code fence, with every finding the skill reported, even one someone has raised on the pull request already:

{\"summary\": \"the change and your verdict, in two or three sentences\",
 \"findings\": [{\"id\": 1,
               \"severity\": \"high, medium, low or nit\",
               \"path\": \"the file, relative to the repository root\",
               \"side\": \"RIGHT for an added or unchanged line, LEFT for a removed one\",
               \"line\": \"its number in the file at the pull request's head for RIGHT, at its base for LEFT; a line inside the pull request's diff wherever the finding allows\",
               \"start_line\": \"the first line when the finding covers a range of lines, else null\",
               \"title\": \"one line\",
               \"body\": \"why it is a problem, with the evidence\",
               \"suggested_comment\": \"the comment to leave on that line, written to the author\"}]}

line, start_line and id are numbers. Give null path and line for a finding about the pull request as a whole. With no findings, give an empty list."
          url (string-join (delq nil (list level url)) " ")))

(defun su-agents-prs--checkout-command (clone worktree number url)
  "The shell command that puts pull request NUMBER in its review WORKTREE.
It fetches the head into CLONE as refs/su-reviews/NUMBER, which no
branch uses, and origin's default branch, so the review diff's
merge-base is current.  It checks the head out detached in WORKTREE,
made the first time and moved to the new head after, so the review
cannot switch the branch of an agent working in CLONE.  Then it writes
URL to agent-review/pr-url in the worktree's git dir, for P, and leaves
the shell there with that directory in $d.  Both r and c run it."
  (let ((ref (concat "refs/su-reviews/" number))
        (q #'shell-quote-argument))
    (format "cd %s && git fetch origin %s %s && { if [ -d %s ]; then git -C %s checkout --detach %s; else git worktree add --detach %s %s; fi; } && cd %s && d=\"$(git rev-parse --absolute-git-dir)/agent-review\" && mkdir -p \"$d\" && printf '%%s\\n' %s > \"$d/pr-url\""
            (funcall q clone)
            (funcall q (format "+refs/pull/%s/head:%s" number ref))
            (funcall q (su-agents-prs--default-branch clone))
            (funcall q worktree) (funcall q worktree) (funcall q ref)
            (funcall q worktree) (funcall q ref)
            (funcall q worktree)
            (funcall q url))))

(defun su-agents-prs--review-command (clone worktree number level url)
  "The shell command a review window runs.
After `su-agents-prs--checkout-command' it runs Claude in WORKTREE
headless on `su-agents-prs--review-prompt' at LEVEL for URL, with only
`su-agents-prs--review-tools'.  Claude's result, whose final reply is
the findings as JSON, goes to agent-review/result.json; whatever
happened, it then calls `su-agents-prs-review-done' in Emacs.  Claude
may not write to a git dir, so the shell writes the file.  A
--json-schema answer does not do: the skill runs as a fork, which then
ends with the structured output itself, so its report is lost."
  (let ((q #'shell-quote-argument))
    (format "%s && rm -f \"$d/result.json\" && claude -p %s --output-format json --permission-mode dontAsk --strict-mcp-config --tools %s --allowedTools %s > \"$d/result.json\"; emacsclient -s orchestrator -e %s"
            (su-agents-prs--checkout-command clone worktree number url)
            (funcall q (su-agents-prs--review-prompt level url))
            ;; The built-in tools there are at all; Bash only as the allowed commands
            "Read,Grep,Glob,Bash,Skill,Agent"
            (mapconcat q su-agents-prs--review-tools " ")
            (funcall q (format "%S" `(su-agents-prs-review-done ,worktree))))))

(defun su-agents-prs--default-branch (clone)
  "The name of origin's default branch in CLONE, as origin/HEAD says."
  (string-remove-prefix "origin/" (car (process-lines "git" "-C" clone "symbolic-ref" "--short"
                                                     "refs/remotes/origin/HEAD"))))

(defun su-agents-prs--row-at-point ()
  "The pull request at point, as its row."
  (let ((url (or (tabulated-list-get-id) (user-error "No pull request on this line"))))
    (seq-find (lambda (row) (equal (plist-get row :url) url)) su-agents-prs--rows)))

(defun su-agents-prs--worktree (row)
  "The review worktree of ROW's pull request."
  (expand-file-name (format "%s-%s" (plist-get row :repo) (plist-get row :number))
                    su-agents-prs-reviews-dir))

(defun su-agents-prs-code-review (level)
  "Review the pull request at point with a headless Claude /code-review.
It runs in a new tmux window in the tmux session this frame shows, in a
worktree of its own at the pull request's head: see
`su-agents-prs--review-command'.  The window does the fetch and
checkout, so Emacs does not wait for them.  When Claude is done, its
findings become review comments on the diff lines, which r opens: see
`su-agents-prs-review-done'.  With a prefix argument, ask for the review
LEVEL first; without, /code-review uses the level you used last.
Nothing is posted to GitHub; P in the review posts what you keep."
  (interactive (list (and current-prefix-arg
                          (completing-read "Review level: " su-agents-prs--review-levels nil t))))
  (let* ((row (su-agents-prs--row-at-point))
         (url (plist-get row :url))
         (clone (su-agents-prs--clone (plist-get row :repo)))
         (number (number-to-string (plist-get row :number)))
         (worktree (su-agents-prs--worktree row))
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
    (message "Reviewing %s#%s headless in tmux window review-%s, worktree %s; its findings load when it is done"
             (plist-get row :repo) number number (abbreviate-file-name worktree))))

(defun su-agents-prs--file-line (rev path line)
  "The text of LINE of PATH at REV, or the empty string if it has none."
  (with-temp-buffer
    (if (and (zerop (call-process "git" nil '(t nil) nil "show" (concat rev ":" path)))
             (progn (goto-char (point-min))
                    (zerop (forward-line (1- line))))
             (not (eobp)))
        (buffer-substring-no-properties (point) (line-end-position))
      "")))

(defun su-agents-prs--finding-text (finding)
  "The text of the review comment made from FINDING.
What it says and why, then `su-review-post-marker' and the suggested
comment, which is what P posts unless you change it."
  (format "[%s] %s\n\n%s\n\n%s\n%s"
          (plist-get finding :severity) (plist-get finding :title)
          (plist-get finding :body)
          su-review-post-marker (plist-get finding :suggested_comment)))

(defun su-agents-prs--add-finding (file base finding)
  "Add FINDING to the comments FILE as an open comment.
A finding on a removed line (LEFT) is read from BASE, any other from
HEAD.  One with no line is on its file, LINE 0; one with no path is on
the change as a whole, `su-review-general-path'."
  (let* ((path (plist-get finding :path))
         (line (and path (plist-get finding :line)))
         (old (equal (plist-get finding :side) "LEFT"))
         (start (plist-get finding :start_line)))
    (su-review--add file
                    (list (or path su-review-general-path)
                          (if old "old" "new")
                          (or line 0)
                          (if line (su-agents-prs--file-line (if old base "HEAD") path line) ""))
                    (su-agents-prs--finding-text finding)
                    (append (list (cons "FINDING" (plist-get finding :id)))
                            (and line start (< start line) (list (cons "START_LINE" start)))))))

(defun su-agents-prs--parse-json (text)
  "TEXT parsed as JSON, objects as plists, or nil if it is not JSON."
  (condition-case nil
      (json-parse-string text :object-type 'plist :array-type 'list
                         :null-object nil :false-object nil)
    (json-error nil)))

(defun su-agents-prs--read-result (file)
  "The review in Claude's result FILE: its final reply, parsed, or an error.
The reply is read from its first { to its last }, should Claude wrap
the JSON in a code fence or a sentence after all.  The result's
session_id is kept in session-id beside FILE first, even for a review
that failed, so S in the review can resume that session."
  (unless (file-exists-p file)
    (error "No %s: the window failed before Claude ran" (abbreviate-file-name file)))
  (let* ((text (with-temp-buffer
                 (insert-file-contents file)
                 (string-trim (buffer-string))))
         (result (or (su-agents-prs--parse-json text)
                     (error "%s is not JSON, Claude failed: %s"
                            (abbreviate-file-name file) (truncate-string-to-width text 200))))
         (_ (when-let* ((session (plist-get result :session_id)))
              (with-temp-file (expand-file-name "session-id" (file-name-directory file))
                (insert session "\n"))))
         (reply (or (plist-get result :result) ""))
         (start (string-search "{" reply))
         (end (and start (string-match "}[^}]*\\'" reply) (1+ (match-beginning 0))))
         (review (and end (su-agents-prs--parse-json (substring reply start end)))))
    (if (plist-member review :findings)
        review
      (error "Claude gave no findings (%s): %s"
             (plist-get result :subtype) (truncate-string-to-width reply 200)))))

(defun su-agents-prs--load-findings (worktree)
  "Load the review in WORKTREE as open review comments; say what it did.
Open comments from an earlier review of the pull request are resolved,
as this one replaces them; your own comments are left alone."
  (require 'su-review)
  (unless (file-directory-p worktree)
    (error "No worktree %s: the fetch or checkout failed" (abbreviate-file-name worktree)))
  (let* ((default-directory (file-name-as-directory worktree))
         (file (su-review--comment-file))
         (dir (file-name-directory file))
         (review (su-agents-prs--read-result (expand-file-name "result.json" dir)))
         (findings (plist-get review :findings))
         (base (car (process-lines "git" "merge-base" "HEAD" "origin/HEAD")))
         (url (with-temp-buffer
                (insert-file-contents (expand-file-name "pr-url" dir))
                (string-trim (buffer-string)))))
    (dolist (comment (su-review--read file))
      (when (and (plist-get comment :finding) (equal (plist-get comment :state) "OPEN"))
        (su-review--edit file (plist-get comment :id) (lambda () (org-todo "RESOLVED")))))
    (when (plist-get review :summary)
      (su-review--add file (list su-review-general-path "new" 0 "")
                      (plist-get review :summary)
                      '(("FINDING" . "summary"))))
    (dolist (finding findings)
      (su-agents-prs--add-finding file base finding))
    (format "Review of %s ready: %d findings as comments; r on it in C-c p opens them"
            url (length findings))))

(defun su-agents-prs-review-done (worktree)
  "Load the headless review in WORKTREE as review comments, and say so.
The review window calls this when Claude exits.  Every finding becomes
an open comment on its line, which you can edit (O in the review) and
post with P.  A review that failed says why instead.  Returns what it
says, which the window prints."
  (message "%s" (condition-case err
                    (su-agents-prs--load-findings worktree)
                  (error (format "Review in %s failed: %s"
                                 (abbreviate-file-name worktree) (error-message-string err))))))

;;; Asking about a pull request under review

(defun su-agents-prs-ask-prompt (file worktree url)
  "The prompt that has a Claude answer the review comments in FILE.
WORKTREE is a checkout of pull request URL, someone else's, under
review: the address-review skill only answers there, see its section
on that.  It has no ; & or |: claude-code-ide splits its command line
with `split-string-shell-command', which cuts at those even quoted."
  (format "Answer my review comments in %s with the address-review skill, for the worktree %s. It is a checkout of %s, someone else's pull request that I am reviewing, so follow the skill's section on a pull request under review: answer what my OPEN comments ask you, as replies in that file, and do nothing else. Change no code and no file but that one, commit nothing, and post nothing to GitHub or anywhere else. Read the code and run read-only git and gh commands to answer."
          file worktree url))

(defconst su-agents-prs--ask-denied
  '("Edit(./**)" "Bash(git commit *)" "Bash(git push *)" "Bash(git checkout *)"
    "Bash(git switch *)" "Bash(git reset *)" "Bash(git rebase *)" "Bash(git stash *)"
    "Bash(gh api *)" "Bash(gh pr comment *)" "Bash(gh pr review *)" "Bash(gh pr merge *)"
    "Bash(gh pr close *)" "Bash(gh pr edit *)" "Bash(gh issue *)" "mcp__ide__executeCode")
  "Denied outright to the Claude that answers review questions, even if
you approve one by mistake: editing any file of the worktree, the git
and gh commands that change the checkout or post, and evaluating Lisp
in this Emacs through claude-code-ide.")

;; claude-code-ide loads only when S asks in a pull request review
(defvar claude-code-ide-cli-extra-flags)
(defvar claude-code-ide-mcp-allowed-tools)
(declare-function claude-code-ide "claude-code-ide" ())
(declare-function claude-code-ide--get-working-directory "claude-code-ide" ())
(declare-function claude-code-ide--display-buffer-in-side-window "claude-code-ide" (buffer))
(declare-function claude-code-ide-send-prompt "claude-code-ide" (&optional prompt session))
(declare-function claude-code-ide-mcp--sessions-for-project "claude-code-ide-mcp" (project-dir))
(declare-function claude-code-ide-mcp-session-buffer "claude-code-ide-mcp" (session))
(declare-function claude-code-ide-mcp-server-get-tool-names "claude-code-ide-mcp-server" (&optional prefix))

(defun su-agents-prs--ask-flags (session prompt)
  "The claude arguments, as one string, that claude-code-ide adds for
the Claude that answers review questions: PROMPT as its first input,
resuming SESSION, the headless review's, if non-nil.  Manual mode, so
what is not allowed asks you; no MCP servers but claude-code-ide's
own, whose --mcp-config is still read; the built-in tools of the
review and Edit; `su-agents-prs--ask-denied' refused.  PROMPT comes
first, as --disallowedTools takes every word after it."
  (let ((q #'shell-quote-argument))
    (string-join (append (list (funcall q prompt))
                         (and session (list "--resume" (funcall q session)))
                         (list "--permission-mode" "manual" "--strict-mcp-config"
                               "--tools" "Read,Grep,Glob,Bash,Skill,Agent,Edit"
                               "--disallowedTools")
                         (mapcar q su-agents-prs--ask-denied))
                 " ")))

(defun su-agents-prs--ask-allowed ()
  "The tools the answering Claude uses without asking, as
`claude-code-ide-mcp-allowed-tools', which claude-code-ide passes as
its one --allowedTools: the review's read-only tools and its Emacs
tools, which only read (xref, imenu, tree-sitter, the project)."
  (append (mapcar #'shell-quote-argument su-agents-prs--review-tools)
          (claude-code-ide-mcp-server-get-tool-names "mcp__emacs-tools__")))

(defun su-agents-prs-ask (worktree file url)
  "Have a Claude in Emacs answer the review comments in FILE on WORKTREE.
WORKTREE is the review worktree of pull request URL.  A claude-code-ide
session in WORKTREE is sent `su-agents-prs-ask-prompt' and shown in its
side window, beside the review.  Without one, one is started there with
`su-agents-prs--ask-flags', resuming the headless review's session if
there was one.  It lives in this Emacs: it ends with it, and the agent
dashboard does not list it."
  (require 'claude-code-ide)
  (let* ((default-directory (file-name-as-directory worktree))
         (prompt (su-agents-prs-ask-prompt file worktree url))
         (existing (car (claude-code-ide-mcp--sessions-for-project (claude-code-ide--get-working-directory))))
         (session-file (expand-file-name "session-id" (file-name-directory file)))
         (session (and (file-exists-p session-file)
                       (with-temp-buffer
                         (insert-file-contents session-file)
                         (string-trim (buffer-string))))))
    (if existing
        (progn
          (claude-code-ide--display-buffer-in-side-window (claude-code-ide-mcp-session-buffer existing))
          (claude-code-ide-send-prompt prompt existing)
          (message "Asked the Claude beside the review to answer your comments"))
      (let ((current-prefix-arg nil)
            (claude-code-ide-cli-extra-flags (su-agents-prs--ask-flags session prompt))
            (claude-code-ide-mcp-allowed-tools (su-agents-prs--ask-allowed)))
        (claude-code-ide))
      (message "%s Claude beside the review to answer your comments"
               (if session "Resumed the review's" "Started a")))))

(defun su-agents-prs--review-ready (what worktree window)
  "Open the review in WORKTREE, of WHAT, in WINDOW if it is still in the
selected frame; else only say it is ready."
  (if (and (window-live-p window) (eq (window-frame window) (selected-frame)))
      (progn (select-window window)
             (su-review worktree))
    (message "Review of %s ready; r on it in C-c p opens it" what)))

(defun su-agents-prs--prepare-review (row window)
  "Bring ROW's review worktree to its pull request's head, then open it.
`su-agents-prs--checkout-command' runs in the background, as in a big
repository it takes tens of seconds; when it is done, the review opens
in WINDOW: see `su-agents-prs--review-ready'.  If it fails, git's text
says why."
  (let* ((clone (su-agents-prs--clone (plist-get row :repo)))
         (number (number-to-string (plist-get row :number)))
         (worktree (su-agents-prs--worktree row))
         (what (format "%s#%s" (plist-get row :repo) number))
         (name (concat "su-agents-prs-review " worktree)))
    (when (process-live-p (get-process name))
      (user-error "Still preparing the review of %s" what))
    (make-directory su-agents-prs-reviews-dir t)
    (let ((default-directory clone)
          (buffer (generate-new-buffer (format " *%s*" name))))
      (make-process
       :name name
       :buffer buffer
       :noquery t
       :connection-type 'pipe
       :command (list "sh" "-c" (su-agents-prs--checkout-command clone worktree number (plist-get row :url)))
       :sentinel
       (lambda (process _event)
         (unless (process-live-p process)
           (unwind-protect
               (if (zerop (process-exit-status process))
                   (su-agents-prs--review-ready what worktree window)
                 (message "Could not prepare the review of %s: %s"
                          what (string-trim (with-current-buffer buffer (buffer-string)))))
             (kill-buffer buffer))))))
    (message "Preparing review of %s..." what)))

(defun su-agents-prs-open-review ()
  "Review the pull request at point yourself, in su-review.
There c on a diff line writes a comment and P posts the open ones as
one GitHub review; the findings of a Claude review made with c are
comments in the same buffer.  The review worktree is made the first
time, in the background, and the review opens when it is ready: see
`su-agents-prs--prepare-review'.  After, one behind the pull request's
head is moved to it the same way, unless it has local changes, which
are left alone; one at the head opens at once."
  (interactive)
  (let* ((row (su-agents-prs--row-at-point))
         (worktree (su-agents-prs--worktree row)))
    (cond ((not (file-directory-p worktree))
           (su-agents-prs--prepare-review row (selected-window)))
          ((equal (car (process-lines "git" "-C" worktree "rev-parse" "HEAD")) (plist-get row :head))
           (su-review worktree))
          ((process-lines "git" "-C" worktree "status" "--porcelain")
           (su-review worktree)
           (message "%s has local changes, so it was left at its commit, not moved to the head of the pull request"
                    (abbreviate-file-name worktree)))
          (t (su-agents-prs--prepare-review row (selected-window))))))

;;; Removing review worktrees

(defvar su-agents-prs--kept-reviews nil
  "Review worktrees whose automatic removal was refused, said once already.")

(defun su-agents-prs--remove-review (row &optional state)
  "Remove ROW's review worktree and its ref, in the background, and say so.
STATE, MERGED or CLOSED, is set when the removal is automatic.
A worktree with local changes, in a submodule too, is kept and the
changes said; when automatic, only the first time this session.  A
clean one is removed with --force, as `git worktree remove' refuses
any worktree with submodules otherwise, as cloud's are; that also
drops its ignored files, such as build output.  The worktree's comments
go with it, as they live in its git dir."
  (let* ((worktree (su-agents-prs--worktree row))
         (number (number-to-string (plist-get row :number)))
         (what (format "%s#%s%s" (plist-get row :repo) number
                       (if state (format " (%s)" (downcase state)) "")))
         (clone (expand-file-name (plist-get row :repo) su-agents-prs-clones-dir))
         (buffer (generate-new-buffer " *su-agents-prs-remove*")))
    (make-process
     :name (concat "su-agents-prs-remove " worktree)
     :buffer buffer
     :noquery t
     :connection-type 'pipe
     :command (list "sh" "-c" (format "s=$(git -C %2$s status --porcelain --ignore-submodules=none) || exit 1; if [ -n \"$s\" ]; then printf 'it has local changes:\\n%%s\\n' \"$s\"; exit 1; fi; git -C %1$s worktree remove --force %2$s && git -C %1$s update-ref -d %3$s"
                                      (shell-quote-argument clone) (shell-quote-argument worktree)
                                      (shell-quote-argument (concat "refs/su-reviews/" number))))
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (unwind-protect
             (if (zerop (process-exit-status process))
                 (progn (setq su-agents-prs--kept-reviews (delete worktree su-agents-prs--kept-reviews))
                        (message "Removed review worktree %s of %s" (abbreviate-file-name worktree) what))
               (unless (and state (member worktree su-agents-prs--kept-reviews))
                 (when state
                   (push worktree su-agents-prs--kept-reviews))
                 (message "Kept review worktree %s of %s: %s" (abbreviate-file-name worktree) what
                          (string-trim (with-current-buffer buffer (buffer-string))))))
           (kill-buffer buffer)))))))

(defun su-agents-prs--review-rows ()
  "The review worktrees there are, each as a row with its pull request's
repo, number and url, read from the worktree's name."
  (and (file-directory-p su-agents-prs-reviews-dir)
       (seq-keep (lambda (name)
                   (and (string-match "\\`\\(.+\\)-\\([0-9]+\\)\\'" name)
                        (let ((repo (match-string 1 name)) (number (match-string 2 name)))
                          (list :repo repo :number (string-to-number number)
                                :url (format "https://github.com/%s/%s/pull/%s" su-agents-prs-org repo number)))))
                 (directory-files su-agents-prs-reviews-dir nil "\\`[^.]"))))

(defun su-agents-prs--busy-p (worktree)
  "Non-nil if a checkout, state check or removal of WORKTREE is running."
  (seq-some (lambda (what) (process-live-p (get-process (concat what " " worktree))))
            '("su-agents-prs-review" "su-agents-prs-state" "su-agents-prs-remove")))

(defun su-agents-prs--clean-reviews ()
  "Remove the review worktrees of pull requests that are merged or closed.
After each fetch, every worktree whose pull request the fetch did not
list has its state asked with `gh pr view', in the background; one can
leave the lists while still open, once you have reviewed it, so not
being listed is not enough.  That is one small call per such worktree
per fetch, cheap enough to repeat, so one closed later is still found.
Merged or closed ones go: see `su-agents-prs--remove-review'.  A
failed call keeps the worktree."
  (dolist (row (su-agents-prs--review-rows))
    (let ((worktree (su-agents-prs--worktree row)))
      (unless (or (seq-find (lambda (listed) (equal (plist-get listed :url) (plist-get row :url)))
                            su-agents-prs--rows)
                  (su-agents-prs--busy-p worktree))
        (let ((buffer (generate-new-buffer " *su-agents-prs-state*")))
          (make-process
           :name (concat "su-agents-prs-state " worktree)
           :buffer buffer
           :noquery t
           :connection-type 'pipe
           ;; Only the state: a failure is told by the exit status alone
           :command (list "sh" "-c" (format "gh pr view %s --json state --jq .state 2>/dev/null"
                                            (shell-quote-argument (plist-get row :url))))
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (let ((state (string-trim (with-current-buffer buffer (buffer-string)))))
                 (kill-buffer buffer)
                 (when (and (zerop (process-exit-status process)) (member state '("MERGED" "CLOSED")))
                   (su-agents-prs--remove-review row state)))))))))))

(defun su-agents-prs-remove-review ()
  "Remove the review worktree of the pull request at point, after asking.
Its comments go with it.  One with local changes is kept: see
`su-agents-prs--remove-review'."
  (interactive)
  (let* ((row (su-agents-prs--row-at-point))
         (worktree (su-agents-prs--worktree row)))
    (unless (file-directory-p worktree)
      (user-error "No review worktree of %s#%s" (plist-get row :repo) (plist-get row :number)))
    (when (su-agents-prs--busy-p worktree)
      (user-error "%s is busy, try again soon" (abbreviate-file-name worktree)))
    (when (y-or-n-p (format "Remove %s and its review comments? " (abbreviate-file-name worktree)))
      (su-agents-prs--remove-review row))))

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
  "r"   #'su-agents-prs-open-review
  "k"   #'su-agents-prs-remove-review
  "U"   #'su-agents-prs-unhide-all
  "g"   #'su-agents-prs-refresh)

(define-derived-mode su-agents-prs-mode tabulated-list-mode "PRs"
  "The pull requests that need you: see `su-agents-prs--reason'.
RET copies the link, m hides one until it changes on GitHub, d
dismisses one for good (until it is closed or merged), D lists the
hidden and dismissed too, dimmed, where m or d on one brings it back,
U brings them all back, r opens one in su-review for you to review,
c has a headless Claude /code-review it in a new tmux window (C-u c
asks for the level), its findings becoming comments in the same
review; there P posts the comments you keep.  k removes one's review
worktree, with its comments; that of a merged or closed one goes by
itself after a fetch.  g fetches now.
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
