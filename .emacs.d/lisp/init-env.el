;;; init-env.el --- Environment configuration -*- lexical-binding: t -*-
;;; Commentary:
;; A daemon or a GUI frame does not inherit the login shell's PATH; a
;; terminal Emacs started from that shell already has it.
;;
;;; Code:

(use-package exec-path-from-shell
  :if (or (daemonp) (memq window-system '(x pgtk)))
  :config
  (setq exec-path-from-shell-check-startup-files nil)
  (setq exec-path-from-shell-variables '("PATH" "MANPATH"))
  (exec-path-from-shell-initialize))

(provide 'init-env)
;;; init-env.el ends here
