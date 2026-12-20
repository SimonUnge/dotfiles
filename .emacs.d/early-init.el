;;; early-init.el --- Early initialization -*- lexical-binding: t -*-
;;; Commentary:
;; Loaded before init.el and package.el.
;;
;;; Code:

;; Collect garbage rarely while starting up, then drop back to a threshold
;; that keeps pauses short during normal use.
(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 32 1024 1024))))

;; LSP servers like Metals send large responses
(setq read-process-output-max (* 1024 1024))

(menu-bar-mode -1)

;;; early-init.el ends here
