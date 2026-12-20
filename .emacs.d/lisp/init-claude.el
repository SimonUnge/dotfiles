;;; init-claude.el --- Claude Code integration -*- lexical-binding: t -*-
;;; Commentary:
;; Claude Code CLI inside Emacs via claude-code-ide.el, rendered with ghostel.
;; On first use ghostel offers to download its prebuilt native module.
;;
;;; Code:

(use-package ghostel
  :ensure t
  :commands (ghostel ghostel-project))

(use-package claude-code-ide
  :vc (:url "https://github.com/manzaltu/claude-code-ide.el" :rev :newest)
  ;; C-c C-' from the README can't be typed in a TTY frame
  :bind ("C-c a" . claude-code-ide-menu)
  :custom
  (claude-code-ide-terminal-backend 'ghostel)
  (claude-code-ide-window-side 'right)
  (claude-code-ide-window-width 100)
  :config
  (claude-code-ide-emacs-tools-setup))

(provide 'init-claude)
;;; init-claude.el ends here
