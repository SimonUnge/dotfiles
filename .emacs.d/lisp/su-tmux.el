;;; su-tmux.el --- Talk to the tmux server -*- lexical-binding: t -*-
;;; Commentary:
;; Lists every tmux pane asynchronously, and runs the actions the agent
;; dashboard offers on one pane: jump to it, send it text, view its
;; output in a buffer, kill it.
;;
;; Listing never blocks Emacs: it runs as an async process and hands the
;; result to a callback.  The per-pane actions run tmux synchronously
;; because they are single, fast, user-initiated commands.
;;
;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'subr-x)

(defconst su-tmux--fields
  '(:id "#{pane_id}"
    :session "#{session_name}"
    :window "#{window_index}"
    :window-name "#{window_name}"
    :pane "#{pane_index}"
    :title "#{pane_title}"
    :command "#{pane_current_command}"
    :path "#{pane_current_path}"
    :pid "#{pane_pid}"
    :device "#{@device}")
  "Plist key for each pane field, and the tmux format it is read from.")

(defconst su-tmux--separator "--su-tmux-ps--"
  "Line that separates the pane list from the process list.")

(defun su-tmux--format ()
  "The `list-panes -F' format: every field of `su-tmux--fields', tab separated."
  (mapconcat #'identity
             (cl-loop for (_key format) on su-tmux--fields by #'cddr
                      collect format)
             "\t"))

(defun su-tmux--children (ps-output)
  "Map each parent pid in PS-OUTPUT to the command lines of its children."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (line (split-string ps-output "\n" t))
      (when (string-match "\\`\\s-*\\([0-9]+\\)\\s-+\\([0-9]+\\)\\s-+\\(.*\\)" line)
        (push (match-string 3 line) (gethash (match-string 2 line) table))))
    table))

(defun su-tmux--service (child-args)
  "The cloud-scaffold service a pane runs, or nil.
`bin/stack' pipes every service through `tee <logs>/<service>.log',
and runs fake-aws as `tail -F <run>/fake-aws.log', so the log file a
child of the pane's shell writes or follows names the service.  The
pane titles `bin/stack' sets do not survive the shell retitling them."
  (seq-some (lambda (args)
              (and (string-match "\\`\\(?:tee\\|tail -F\\) .*/\\([^/ ]+\\)\\.log\\'" args)
                   (match-string 1 args)))
            child-args))

(defun su-tmux--pane (line children)
  "Parse one `list-panes' LINE into a plist, with its :service from CHILDREN."
  (let ((pane (cl-loop for (key _format) on su-tmux--fields by #'cddr
                       for value in (split-string line "\t")
                       append (list key value))))
    (plist-put pane :service
               (su-tmux--service (gethash (plist-get pane :pid) children)))))

(defun su-tmux--parse (output)
  "Parse the combined pane and process OUTPUT into a list of pane plists."
  (pcase-let* ((`(,panes ,ps) (split-string output
                                            (concat "^" su-tmux--separator "\n")))
               (children (su-tmux--children ps)))
    (mapcar (lambda (line) (su-tmux--pane line children))
            (split-string panes "\n" t))))

(defun su-tmux-list-panes (callback)
  "List every tmux pane asynchronously, then call CALLBACK with the plists.
One process runs both `tmux list-panes' and `ps', so a refresh costs a
single fork whatever the number of panes.  Returns the process."
  (let ((buffer (generate-new-buffer " *su-tmux-list*")))
    (make-process
     :name "su-tmux-list"
     :buffer buffer
     :noquery t
     :connection-type 'pipe
     ;; ps lists only the children of the panes' shells: the whole
     ;; process table is megabytes of java command lines.  ps exits 1
     ;; when no pane has a child, which is not a failure.
     :command (list "sh" "-c"
                    (format "panes=$(tmux list-panes -a -F %s) && printf '%%s\\n' \"$panes\" && echo %s && { ps -o pid=,ppid=,args= --ppid \"$(printf '%%s\\n' \"$panes\" | cut -f%d | paste -sd, -)\" || [ $? -eq 1 ]; }"
                            (shell-quote-argument (su-tmux--format))
                            su-tmux--separator
                            (1+ (/ (seq-position su-tmux--fields :pid) 2))))
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (unwind-protect
             (let ((output (with-current-buffer buffer (buffer-string))))
               (if (zerop (process-exit-status process))
                   (funcall callback (su-tmux--parse output))
                 (message "su-tmux: listing panes failed: %s" (string-trim output))))
           (kill-buffer buffer)))))))

(defun su-tmux--run (&rest args)
  "Run tmux with ARGS synchronously and return its trimmed output.
Signals an error if tmux fails."
  (with-temp-buffer
    (unless (zerop (apply #'call-process "tmux" nil t nil args))
      (error "tmux %s: %s" (car args) (string-trim (buffer-string))))
    (string-trim (buffer-string))))

(defun su-tmux-jump (pane-id)
  "Switch the tmux client showing this frame to PANE-ID.
The frame's terminal device is the tmux client to move, so the jump
happens in tmux itself and nothing is nested inside Emacs.

The pane the client showed, this Emacs, is saved in the global tmux
option @su-return, for the `prefix e' binding in .tmux.conf to come
back to.  tmux's own `prefix L' only returns to another session, and
Emacs and the agents usually share one."
  (let ((tty (terminal-name (frame-terminal))))
    (unless (and tty (string-prefix-p "/dev/" tty) (getenv "TMUX"))
      (user-error "This frame is not a terminal inside tmux"))
    (su-tmux--run "set-option" "-g" "@su-return"
                  (su-tmux--run "display-message" "-p" "-c" tty "#{pane_id}"))
    (su-tmux--run "select-window" "-t" pane-id)
    (su-tmux--run "select-pane" "-t" pane-id)
    (su-tmux--run "switch-client" "-c" tty "-t" pane-id)))

(defun su-tmux-send (pane-id text)
  "Type TEXT into PANE-ID as one bracketed paste, then press Enter.
A paste keeps multi-line TEXT as one input; typed with `send-keys',
each newline would press Enter and submit a line at a time."
  (with-temp-buffer
    (insert text)
    (unless (zerop (call-process-region (point-min) (point-max) "tmux" nil t nil
                                        "load-buffer" "-b" "su-send" "-"))
      (error "tmux load-buffer: %s" (string-trim (buffer-string)))))
  (su-tmux--run "paste-buffer" "-p" "-d" "-b" "su-send" "-t" pane-id)
  (su-tmux--run "send-keys" "-t" pane-id "Enter"))

(defun su-tmux-kill-pane (pane-id)
  "Kill PANE-ID and whatever runs in it."
  (su-tmux--run "kill-pane" "-t" pane-id))

;;; Pane view

(defcustom su-tmux-view-interval 2
  "Seconds between refreshes of a visible pane view."
  :type 'number
  :group 'tools)

(defcustom su-tmux-view-lines 500
  "Lines of scrollback a pane view shows."
  :type 'integer
  :group 'tools)

(defvar-local su-tmux-view--pane nil
  "The tmux pane this view buffer shows.")

(defvar-local su-tmux-view--timer nil
  "Timer that refreshes this view buffer.")

(defvar-local su-tmux-view--busy nil
  "Non-nil while a capture for this view is running.")

(define-derived-mode su-tmux-view-mode special-mode "tmux-view"
  "Read-only copy of a tmux pane's output, refreshed while it is visible."
  (setq-local truncate-lines t)
  (add-hook 'kill-buffer-hook #'su-tmux-view--stop nil t))

(defun su-tmux-view--stop ()
  "Cancel this view buffer's refresh timer."
  (when (timerp su-tmux-view--timer)
    (cancel-timer su-tmux-view--timer)))

(defun su-tmux-view--show (buffer output)
  "Replace BUFFER's text with OUTPUT, following the end if point was there."
  (with-current-buffer buffer
    (let ((text (ansi-color-apply (string-trim-right output)))
          (inhibit-read-only t))
      (unless (equal text (buffer-string))
        (let ((follow (eobp))
              (line (line-number-at-pos)))
          (erase-buffer)
          (insert text)
          (if follow
              (goto-char (point-max))
            (goto-char (point-min))
            (forward-line (1- line))))))))

(defun su-tmux-view--tick (buffer)
  "Capture BUFFER's pane again if BUFFER is visible and no capture runs."
  (if (not (buffer-live-p buffer))
      nil
    (with-current-buffer buffer
      (when (and (get-buffer-window buffer t) (not su-tmux-view--busy))
        (setq su-tmux-view--busy t)
        (let ((output (generate-new-buffer " *su-tmux-capture*")))
          (make-process
           :name "su-tmux-capture"
           :buffer output
           :noquery t
           :connection-type 'pipe
           :command (list "tmux" "capture-pane" "-p" "-e" "-J"
                          "-S" (number-to-string (- su-tmux-view-lines))
                          "-t" su-tmux-view--pane)
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (unwind-protect
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer (setq su-tmux-view--busy nil))
                     (let ((text (with-current-buffer output (buffer-string))))
                       (if (zerop (process-exit-status process))
                           (su-tmux-view--show buffer text)
                         (with-current-buffer buffer
                           (su-tmux-view--stop)
                           (setq header-line-format
                                 (format "Pane gone: %s" (string-trim text)))))))
                 (kill-buffer output))))))))))

(defun su-tmux-view (pane-id name)
  "Show PANE-ID's output in a buffer named after NAME, refreshed while visible."
  (let ((buffer (get-buffer-create (format "*tmux %s*" name))))
    (with-current-buffer buffer
      (unless (and (eq major-mode 'su-tmux-view-mode)
                   (equal su-tmux-view--pane pane-id)
                   (memq su-tmux-view--timer timer-list))
        (su-tmux-view--stop)
        (su-tmux-view-mode)
        (setq su-tmux-view--pane pane-id)
        (setq su-tmux-view--timer
              (run-with-timer 0 su-tmux-view-interval #'su-tmux-view--tick buffer))))
    (pop-to-buffer buffer)))

(provide 'su-tmux)
;;; su-tmux.el ends here
