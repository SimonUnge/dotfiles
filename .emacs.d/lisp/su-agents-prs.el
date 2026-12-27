;;; su-agents-prs.el --- The pull requests that need you, in the agent dashboard -*- lexical-binding: t -*-
;;; Commentary:
;; A buffer, `su-agents-prs' (C-c p), with only the pull requests that
;; need you, each with one reason, and one line at the top of the agent
;; dashboard counting them, where RET opens the buffer:
;;
;;   review     a review was asked of you personally; overdue after one
;;              working day
;;   merge      one of yours is approved, its checks passed and it has
;;              no conflicts
;;   mentioned  someone else's mentions you
;;   stale      one of yours, drafts too, has had no activity for
;;              `su-agents-prs-stale-days' days: close it or push it on
;;
;; Everything else is left out: drafts in progress, pull requests
;; waiting on others, team-wide review requests.  GitHub cannot tell a
;; mention you handled from one you did not, so m on a row hides it until
;; it changes on GitHub again.  RET copies its link: Emacs runs in a
;; terminal on the dev box, far from the browser.
;;
;; One GraphQL query through `gh' runs in the background every
;; `su-agents-prs-interval' seconds and on g, so the dashboard never
;; waits for GitHub.
;;
;;; Code:

(require 'seq)
(require 'subr-x)
(require 'su-agents)

(defgroup su-agents-prs nil
  "The pull requests that need you, in the agent dashboard."
  :group 'su-agents)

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
   author { login } repository { name }
   commits(last: 1) { nodes { commit { statusCheckRollup { state } } } }
   timelineItems(itemTypes: [REVIEW_REQUESTED_EVENT], last: 20) {
     nodes { ... on ReviewRequestedEvent { createdAt requestedReviewer { ... on User { login } } } } }"
  "The fields read for each pull request.")

(defun su-agents-prs--query ()
  "One query with a search for each reason, and who you are."
  (let ((search (lambda (name)
                  (format "%s: search(query: $%s, type: ISSUE, first: 50) { nodes { ... on PullRequest { %s } } }"
                          name name su-agents-prs--fields))))
    (format "query($review: String!, $merge: String!, $mentioned: String!, $stale: String!) { viewer { login } %s }"
            (mapconcat search '("review" "merge" "mentioned" "stale") " "))))

(defun su-agents-prs--searches ()
  "The GitHub search for each reason, as (NAME . QUERY)."
  (let ((base (format "is:pr is:open archived:false org:%s" su-agents-prs-org))
        (stale (format-time-string "%F" (time-subtract nil (days-to-time su-agents-prs-stale-days)))))
    `(("review" . ,(concat base " user-review-requested:@me"))
      ("merge" . ,(concat base " author:@me draft:false review:approved"))
      ("mentioned" . ,(concat base " mentions:@me -author:@me"))
      ("stale" . ,(concat base " author:@me updated:<" stale)))))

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

(defun su-agents-prs--reason (name pr me)
  "PR's reason to be shown, from search NAME, as (REASON . SINCE), or nil.
SINCE is when it started to need you, in epoch seconds."
  (pcase name
    ("review"
     (let ((since (or (su-agents-prs--requested-at pr me)
                      (su-agents-prs--time (plist-get pr :createdAt)))))
       (cons (if (> (su-agents-prs--weekday-seconds since (float-time)) 86400) "overdue" "review")
             since)))
    ("merge"
     (let ((checks (plist-get (plist-get (plist-get (car (plist-get (plist-get pr :commits) :nodes)) :commit)
                                         :statusCheckRollup)
                              :state)))
       ;; The search found it approved.  reviewDecision is empty in repos
       ;; that require no review, so only a later change request rules it out.
       (and (not (equal (plist-get pr :reviewDecision) "CHANGES_REQUESTED"))
            (equal (plist-get pr :mergeable) "MERGEABLE")
            (member checks '(nil "SUCCESS"))
            (cons "merge" (su-agents-prs--time (plist-get pr :updatedAt))))))
    ("mentioned" (cons "mentioned" (su-agents-prs--time (plist-get pr :updatedAt))))
    ("stale" (cons "stale" (su-agents-prs--time (plist-get pr :updatedAt))))))

(defun su-agents-prs--rows-from (data)
  "The rows from the query's DATA: one per pull request, its first reason."
  (let ((me (plist-get (plist-get data :viewer) :login))
        rows)
    (dolist (name '("review" "merge" "mentioned" "stale"))
      (dolist (pr (plist-get (plist-get data (intern (concat ":" name))) :nodes))
        (unless (seq-find (lambda (row) (equal (plist-get row :url) (plist-get pr :url))) rows)
          (when-let* ((reason (su-agents-prs--reason name pr me)))
            (push (list :url (plist-get pr :url)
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
  "Redraw the pull requests buffer and the dashboard's summary, where they exist."
  (when-let* ((buffer (get-buffer su-agents-prs-buffer-name)))
    (with-current-buffer buffer
      (su-agents-prs--print)))
  (when-let* ((buffer (get-buffer su-agents-buffer-name)))
    (with-current-buffer buffer
      (su-agents--render))))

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
                         (setq su-agents-prs--rows
                               (su-agents-prs--rows-from
                                (plist-get (with-current-buffer buffer
                                             (json-parse-string (buffer-string) :object-type 'plist
                                                                :array-type 'list :null-object nil
                                                                :false-object nil))
                                           :data))
                               su-agents-prs--error nil)
                       (setq su-agents-prs--error
                             (string-trim (with-current-buffer " *su-agents-prs-stderr*" (buffer-string)))))
                   (kill-buffer buffer)
                   (with-current-buffer " *su-agents-prs-stderr*" (erase-buffer))
                   (su-agents-prs--redraw)))))))))

(defun su-agents-prs--hidden-p (row)
  "Non-nil if ROW was hidden with m and has not changed since."
  (equal (gethash (plist-get row :url) su-agents-prs--hidden) (plist-get row :updated)))

(defun su-agents-prs--age (since)
  "How long ago SINCE was, as 3h or 2d."
  (let ((seconds (- (float-time) since)))
    (if (< seconds 86400)
        (format "%dh" (/ seconds 3600))
      (format "%dd" (/ seconds 86400)))))

(defconst su-agents-prs--order '("overdue" "review" "merge" "mentioned" "stale")
  "The reasons, most urgent first.")

(defun su-agents-prs--face (reason)
  "The face REASON is shown in."
  (pcase reason
    ((or "overdue" "review") 'error)
    ("merge" 'success)
    ("mentioned" 'warning)
    (_ 'shadow)))

(defun su-agents-prs--shown ()
  "The pull requests not hidden with m.
Most urgent first, the oldest first within a reason."
  (sort (seq-remove #'su-agents-prs--hidden-p su-agents-prs--rows)
        (lambda (a b)
          (let ((ra (seq-position su-agents-prs--order (plist-get a :reason)))
                (rb (seq-position su-agents-prs--order (plist-get b :reason))))
            (if (= ra rb)
                (< (plist-get a :since) (plist-get b :since))
              (< ra rb))))))

;;; The dashboard's summary

(defconst su-agents-prs--summary-id "prs:summary"
  "The id of the dashboard's summary row.")

(defun su-agents-prs--group ()
  "The dashboard's Pull requests group: one row counting them by reason.
Nothing when no pull request needs you and the last fetch worked."
  (let ((shown (su-agents-prs--shown)))
    (when (or shown su-agents-prs--error)
      (list (cons (propertize "Pull requests" 'face 'bold)
                  (list (list su-agents-prs--summary-id
                              (vector (if su-agents-prs--error
                                          (propertize "gh failed" 'face 'error)
                                        (propertize (number-to-string (length shown)) 'face 'bold))
                                      (if su-agents-prs--error
                                          (truncate-string-to-width su-agents-prs--error
                                                                    (alist-get 1 su-agents--column-caps) nil nil "…")
                                        (mapconcat (lambda (reason)
                                                     (propertize (format "%d %s" (seq-count (lambda (row) (equal (plist-get row :reason) reason)) shown)
                                                                         reason)
                                                                 'face (su-agents-prs--face reason)))
                                                   (seq-filter (lambda (reason)
                                                                 (seq-find (lambda (row) (equal (plist-get row :reason) reason)) shown))
                                                               su-agents-prs--order)
                                                   ", "))
                                      ""
                                      (propertize "RET or C-c p opens them" 'face 'shadow)))))))))

(defun su-agents-prs--row-action (action id)
  "Handle ACTION on the dashboard's summary row ID: RET opens the list."
  (when (equal id su-agents-prs--summary-id)
    (pcase action
      ('jump (su-agents-prs)))
    t))

(defun su-agents-refresh-all ()
  "List tmux again and fetch the pull requests."
  (interactive)
  (su-agents-refresh)
  (su-agents-prs-refresh))

;;; The pull requests buffer

(defun su-agents-prs--print ()
  "Fill the pull requests buffer from the last fetch."
  (let ((shown (su-agents-prs--shown))
        (hidden (seq-count #'su-agents-prs--hidden-p su-agents-prs--rows)))
    (setq tabulated-list-entries
          (mapcar (lambda (row)
                    (let ((reason (plist-get row :reason)))
                      (list (plist-get row :url)
                            (vector (propertize reason 'face (su-agents-prs--face reason))
                                    (plist-get row :repo)
                                    (format "#%s" (plist-get row :number))
                                    ;; `tabulated-list-print' truncates a cell only at the window edge
                                    (truncate-string-to-width (plist-get row :title) 70 nil nil "…")
                                    (truncate-string-to-width
                                     (if (member reason '("merge" "stale")) "you" (concat "@" (plist-get row :author)))
                                     20 nil nil "…")
                                    (su-agents-prs--age (plist-get row :since))))))
                  shown))
    (setq mode-line-process
          (cond (su-agents-prs--error (propertize (format " gh failed: %s" su-agents-prs--error) 'face 'error))
                ((> hidden 0) (format " %d hidden, U shows" hidden))))
    (tabulated-list-print t)))

(defun su-agents-prs-copy ()
  "Copy the link of the pull request at point."
  (interactive)
  (let ((url (or (tabulated-list-get-id) (user-error "No pull request on this line"))))
    (kill-new url)
    (message "Copied %s" url)))

(defun su-agents-prs-hide ()
  "Hide the pull request at point until it changes on GitHub."
  (interactive)
  (let* ((url (or (tabulated-list-get-id) (user-error "No pull request on this line")))
         (row (seq-find (lambda (row) (equal (plist-get row :url) url)) su-agents-prs--rows)))
    (puthash url (plist-get row :updated) su-agents-prs--hidden)
    (su-agents-prs--redraw)))

(defun su-agents-prs-unhide-all ()
  "Show every pull request hidden with m again."
  (interactive)
  (clrhash su-agents-prs--hidden)
  (su-agents-prs--redraw))

(defvar-keymap su-agents-prs-mode-map
  :parent tabulated-list-mode-map
  "RET" #'su-agents-prs-copy
  "m"   #'su-agents-prs-hide
  "U"   #'su-agents-prs-unhide-all
  "g"   #'su-agents-prs-refresh)

(define-derived-mode su-agents-prs-mode tabulated-list-mode "PRs"
  "The pull requests that need you: see `su-agents-prs--reason'.
RET copies the link, m hides one until it changes on GitHub, U shows
the hidden again, g fetches now.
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

(add-hook 'su-agents-group-functions #'su-agents-prs--group)
(add-hook 'su-agents-row-functions #'su-agents-prs--row-action)
(keymap-set su-agents-mode-map "g" #'su-agents-refresh-all)
(when (timerp su-agents-prs--timer)
  (cancel-timer su-agents-prs--timer))
(setq su-agents-prs--timer (run-with-timer 0 su-agents-prs-interval #'su-agents-prs-refresh))

(provide 'su-agents-prs)
;;; su-agents-prs.el ends here
