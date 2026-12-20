;;; init-erlang.el --- Erlang configuration -*- lexical-binding: t -*-
;;; Commentary:
;; Erlang-specific settings and key bindings
;;
;;; Code:

(use-package erlang
  :mode (("\\.erl\\'" . erlang-mode)
         ("\\.hrl\\'" . erlang-mode))
  :config
  ;; erl-find-source is a local checkout that not every machine has;
  ;; without it M-. stays on xref
  (when (load "~/git/erl-find-source/erl-find-source" t)
    (define-key erlang-mode-map (kbd "M-.") 'erlfs-find-source-under-point)
    (define-key erlang-mode-map (kbd "M-,") 'erlfs-find-source-unwind)
    (define-key erlang-mode-map (kbd "M-?") 'erlfs-find-callers)))

(provide 'init-erlang)
;;; init-erlang.el ends here
