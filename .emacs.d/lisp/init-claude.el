;;; init-claude.el --- Claude Code integration -*- lexical-binding: t -*-
;;; Commentary:
;; Claude sessions live in tmux; Emacs is the control panel over them.
;; su-agents is the dashboard and mode-line counter, su-review the local
;; review comments on a worktree's diff.  claude-code-ide runs a Claude
;; inside Emacs: on C-c A, and for S in the review of a pull request,
;; which answers questions beside the diff.
;;
;;; Code:

(use-package su-agents
  :ensure nil
  :bind ("C-c a" . su-agents)
  ;; The mode-line counter works before the dashboard is first opened
  :hook (after-init . su-agents-watch-mode))

;; Records the Claude sessions as they run; R in the dashboard resumes
;; them after a reboot, W saves now
(use-package su-agents-restore
  :ensure nil
  :after su-agents
  :demand t
  :commands (su-agents-restore su-agents-save))

;; The pull requests that need you: reviews asked of you, yours ready
;; to merge, mentions, and yours gone stale.  Loaded at start so the
;; list is fetched before you first open it.
(use-package su-agents-prs
  :ensure nil
  :demand t
  :bind ("C-c p" . su-agents-prs))

(use-package su-review
  :ensure nil
  :commands su-review
  :bind ("C-c r" . su-review))

(use-package ghostel
  :commands (ghostel ghostel-project))

(use-package claude-code-ide
  :vc (:url "https://github.com/manzaltu/claude-code-ide.el" :rev :newest)
  ;; C-c C-' from the README can't be typed in a TTY frame
  :bind ("C-c A" . claude-code-ide-menu)
  :custom
  (claude-code-ide-terminal-backend 'ghostel)
  (claude-code-ide-window-side 'right)
  (claude-code-ide-window-width 100)
  :config
  (claude-code-ide-emacs-tools-setup))

(provide 'init-claude)
;;; init-claude.el ends here
