;;; init-editing.el --- Editing configuration -*- lexical-binding: t -*-
;;; Commentary:
;; General editing settings and preferences
;;
;;; Code:

(setq-default indent-tabs-mode nil)

;; File handling
(setq create-lockfiles nil)
(setq backup-directory-alist `((".*" . ,temporary-file-directory)))
(setq auto-save-file-name-transforms `((".*" ,temporary-file-directory t)))

;; Special handling for "Edit with Emacs" browser extension
(setq same-window-regexps '("Update\.html"))

(dolist (hook '(c-mode-hook erlang-mode-hook yang-mode-hook
                org-mode-hook python-mode-hook))
  (add-hook hook (lambda ()
                   (add-hook 'write-file-functions 'delete-trailing-whitespace nil t))))

(use-package avy
  :bind ("C-c j" . avy-goto-char-timer))

(provide 'init-editing)
;;; init-editing.el ends here
