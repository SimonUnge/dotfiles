;;; su-agents-prs.el --- The pull requests that need you, in the agent dashboard -*- lexical-binding: t -*-
;;; Commentary:
;; A "Pull requests" group at the top of the dashboard, with only the
;; pull requests that need you, each with one reason:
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

(defun su-agents-prs--redraw ()
  "Redraw the dashboard if it exists."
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

(defun su-agents-prs--entry (row)
  "ROW as a dashboard entry."
  (let ((reason (plist-get row :reason)))
    (list (concat "pr:" (plist-get row :url))
          (vector (propertize reason 'face (pcase reason
                                             ((or "overdue" "review") 'error)
                                             ("merge" 'success)
                                             ("mentioned" 'warning)
                                             (_ 'shadow)))
                  (truncate-string-to-width (format "#%s %s" (plist-get row :number) (plist-get row :title))
                                            (alist-get 1 su-agents--column-caps) nil nil "…")
                  (truncate-string-to-width (plist-get row :repo) (alist-get 2 su-agents--column-caps) nil nil "…")
                  (if (member reason '("merge" "stale"))
                      (su-agents-prs--age (plist-get row :since))
                    (format "@%s %s" (plist-get row :author) (su-agents-prs--age (plist-get row :since))))))))

(defun su-agents-prs--group ()
  "The Pull requests group, or nothing when no pull request needs you."
  (let* ((shown (seq-remove #'su-agents-prs--hidden-p su-agents-prs--rows))
         (hidden (- (length su-agents-prs--rows) (length shown)))
         (heading (concat (propertize "Pull requests" 'face 'bold)
                          (cond (su-agents-prs--error
                                 (propertize (format "  (gh failed: %s)"
                                                     (truncate-string-to-width su-agents-prs--error 60 nil nil "…"))
                                             'face 'error))
                                ((> hidden 0)
                                 (propertize (format "  (%d hidden with m)" hidden) 'face 'shadow))))))
    (when (or shown su-agents-prs--error)
      (list (cons heading
                  (mapcar #'su-agents-prs--entry
                          (sort shown (lambda (a b)
                                        (let ((ra (seq-position su-agents-prs--order (plist-get a :reason)))
                                              (rb (seq-position su-agents-prs--order (plist-get b :reason))))
                                          (if (= ra rb)
                                              (< (plist-get a :since) (plist-get b :since))
                                            (< ra rb)))))))))))

(defun su-agents-prs--row-action (action id)
  "Handle ACTION on the dashboard row ID if it is a pull request."
  (when (and id (string-prefix-p "pr:" id))
    (let* ((url (string-remove-prefix "pr:" id))
           (row (seq-find (lambda (row) (equal (plist-get row :url) url)) su-agents-prs--rows)))
      (pcase action
        ('jump (kill-new url) (message "Copied %s" url))
        ('mark-seen (when row
                      (puthash url (plist-get row :updated) su-agents-prs--hidden)
                      (su-agents-prs--redraw))))
      t)))

(defun su-agents-refresh-all ()
  "List tmux again and fetch the pull requests."
  (interactive)
  (su-agents-refresh)
  (su-agents-prs-refresh))

(add-hook 'su-agents-group-functions #'su-agents-prs--group)
(add-hook 'su-agents-row-functions #'su-agents-prs--row-action)
(keymap-set su-agents-mode-map "g" #'su-agents-refresh-all)
(when (timerp su-agents-prs--timer)
  (cancel-timer su-agents-prs--timer))
(setq su-agents-prs--timer (run-with-timer 0 su-agents-prs-interval #'su-agents-prs-refresh))

(provide 'su-agents-prs)
;;; su-agents-prs.el ends here
